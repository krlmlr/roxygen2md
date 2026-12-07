# Tags whose text is Markdown prose in which a code span may name a function.
parens_prose_tags <- c(
  "title", "description", "details", "param", "return", "returns",
  "section", "seealso", "note", "format", "field", "slot", "describeIn"
)

check_functions <- function(functions, call = caller_env()) {
  if (is.null(functions)) {
    cli::cli_abort(
      "{.arg functions} must be supplied with {.code scope = \"parens\"}.",
      call = call
    )
  }
  if (!is.character(functions) || anyNA(functions)) {
    cli::cli_abort(
      "{.arg functions} must be a character vector without missing values.",
      call = call
    )
  }
  invisible(functions)
}

# Appends `()` to Markdown code spans in `text`, a single string,
# that consist of a name in `functions`.
# Everything that is not clearly prose is left alone.
add_parens <- function(text, functions) {
  lines <- strsplit(paste0(text, "\n"), "\n", fixed = TRUE)[[1]]
  content <- sub("^\\s*#+' ?", "", lines)

  tag <- rep(NA_character_, length(lines))
  is_tag <- grepl("^\\s*@[[:alpha:]]", content)
  tag[is_tag] <- sub("^\\s*@([[:alnum:]]+).*$", "\\1", content[is_tag])

  # Without Markdown, backticks do not delimit code
  if ("noMd" %in% tag) {
    return(text)
  }

  functions <- setdiff(functions, parens_param_names(content[which(tag == "param")]))

  is_blank <- grepl("^\\s*$", content)
  fence <- rep(NA_character_, length(lines))
  is_fence <- grepl("^\\s*(```|~~~)", content)
  fence[is_fence] <- sub("^\\s*(```|~~~).*$", "\\1", content[is_fence])

  # Lines that belong to the paragraph that starts at the same index, or zero
  paragraph <- integer(length(lines))
  current <- 0L
  prose <- TRUE
  open_fence <- NA_character_

  for (i in seq_along(lines)) {
    if (!is.na(tag[[i]])) {
      prose <- tag[[i]] %in% parens_prose_tags
      open_fence <- NA_character_
      current <- i
    } else if (!is.na(open_fence)) {
      if (identical(fence[[i]], open_fence)) {
        open_fence <- NA_character_
      }
      current <- 0L
      next
    } else if (!is.na(fence[[i]])) {
      open_fence <- fence[[i]]
      current <- 0L
      next
    } else if (is_blank[[i]]) {
      current <- 0L
      next
    } else if (current == 0L) {
      current <- i
    }

    if (prose) {
      paragraph[[i]] <- current
    }
  }

  for (start in setdiff(unique(paragraph), 0L)) {
    idx <- which(paragraph == start)
    # Indented code block
    if (is.na(tag[[start]]) && grepl("^ {4}|^ *\t", content[[start]])) {
      next
    }
    new <- add_parens_paragraph(paste(lines[idx], collapse = "\n"), functions)
    lines[idx] <- strsplit(paste0(new, "\n"), "\n", fixed = TRUE)[[1]]
  }

  paste(lines, collapse = "\n")
}

parens_param_names <- function(content) {
  names <- sub("^\\s*@param\\s+(\\S*).*$", "\\1", content)
  unlist(strsplit(names, ",", fixed = TRUE))
}

add_parens_paragraph <- function(text, functions) {
  # Escaped backticks and Rd macros with arguments make the extent of code spans ambiguous
  if (grepl("\\\\`|\\\\[[:alnum:]]+[{[]", text)) {
    return(text)
  }

  ticks <- gregexpr("`+", text)[[1]]
  if (ticks[[1]] == -1L) {
    return(text)
  }
  starts <- as.integer(ticks)
  widths <- attr(ticks, "match.length")

  name <- "(?:[[:alpha:]]|[.](?![0-9]))[[:alnum:]._]*"
  rx <- paste0("^(?:", name, "::)?", name, "$")

  insert <- integer()
  i <- 1L
  while (i <= length(starts)) {
    # A code span is closed by the next run of backticks of the same length
    j <- which(widths == widths[[i]] & seq_along(widths) > i)[1]
    if (is.na(j)) {
      i <- i + 1L
      next
    }

    if (widths[[i]] == 1L) {
      code <- substr(text, starts[[i]] + 1L, starts[[j]] - 1L)
      before <- substr(text, starts[[i]] - 1L, starts[[i]] - 1L)
      after <- substr(text, starts[[j]] + 1L, starts[[j]] + 1L)
      if (
        grepl(rx, code, perl = TRUE) &&
          code %in% functions &&
          before != "[" &&
          !(after %in% c("]", "("))
      ) {
        insert <- c(insert, starts[[j]])
      }
    }

    i <- j + 1L
  }

  for (pos in rev(insert)) {
    text <- paste0(substr(text, 1L, pos - 1L), "()", substr(text, pos, nchar(text)))
  }

  text
}

# The transformer used by `transform_files()` for `scope = "parens"`.
# The known functions are those defined at the top level of `files`,
# each roxygen2 block is processed on its own
# so that the arguments of the documented function can be excluded.
parens_transformer <- function(files, package = desc::desc_get("Package")) {
  functions <- find_package_functions(files)
  functions <- c(functions, paste0(package, "::", functions))

  function(text) {
    defs <- find_definitions(text)
    roxy_lines <- get_roxy_lines(text)

    runs <- rle(roxy_lines)
    ends <- cumsum(runs$lengths)
    starts <- ends - runs$lengths + 1L

    new_text <- text
    for (k in which(runs$values)) {
      idx <- seq(starts[[k]], ends[[k]])
      block_functions <- setdiff(functions, block_formals(defs, starts[[k]], ends[[k]]))
      block <- paste(text[idx], collapse = "\n")
      new_text[idx] <- strsplit(markdownify(block, "parens", functions = block_functions), "\n")[[1]]
    }

    new_text
  }
}

# Names that are only ever bound to a function literal at the top level of `files`
find_package_functions <- function(files) {
  defs <- lapply(files, function(path) {
    find_definitions(brio::read_lines(path), path)
  })
  name <- as.character(unlist(lapply(defs, function(x) x$name)))
  is_function <- as.logical(unlist(lapply(defs, function(x) x$is_function)))

  name <- name[!is.na(name)]
  is_function <- is_function[!is.na(is_function)]
  setdiff(unique(name[is_function]), name[!is_function])
}

# Describes the top-level expressions in `text`, the lines of an R file:
# the lines they span, and for assignments of the form `name <- value`
# the name, if the value is a function literal, and the names of its arguments.
find_definitions <- function(text, path = NULL) {
  exprs <- tryCatch(
    parse(text = text, keep.source = TRUE),
    error = function(e) {
      if (is.null(path)) {
        cli::cli_abort("Can't parse R code.", parent = e)
      } else {
        cli::cli_abort("Can't parse {.file {path}}.", parent = e)
      }
    }
  )
  srcrefs <- attr(exprs, "srcref")

  n <- length(exprs)
  out <- list(
    start = integer(n),
    end = integer(n),
    name = rep(NA_character_, n),
    is_function = rep(NA, n),
    formals = rep(list(character()), n)
  )

  for (i in seq_len(n)) {
    expr <- exprs[[i]]
    out$start[[i]] <- srcrefs[[i]][[1]]
    out$end[[i]] <- srcrefs[[i]][[3]]

    is_assignment <-
      is.call(expr) &&
      (identical(expr[[1]], quote(`<-`)) || identical(expr[[1]], quote(`=`))) &&
      (is.symbol(expr[[2]]) || is_string(expr[[2]]))
    if (!is_assignment) {
      next
    }

    out$name[[i]] <- as.character(expr[[2]])
    value <- expr[[3]]
    out$is_function[[i]] <- is.call(value) && identical(value[[1]], quote(`function`))
    if (out$is_function[[i]]) {
      out$formals[[i]] <- as.character(names(value[[2]]))
    }
  }

  out
}

# The arguments of the function that follows or encloses the roxygen2 block
# spanning the lines from `start` to `end`.
block_formals <- function(defs, start, end) {
  after <- which(defs$start > end)[1]
  around <- which(defs$start <= start & defs$end >= end)
  unlist(defs$formals[c(after[!is.na(after)], around)])
}
