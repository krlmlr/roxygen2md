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
  if (is.na(text)) {
    return(NA_character_)
  }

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
  # A fence is a run of at least three backticks or tildes at the start of a line
  fence <- rep(NA_character_, length(lines))
  is_fence <- grepl("^\\s*(```|~~~)", content)
  fence[is_fence] <- sub("^\\s*(`+|~+).*$", "\\1", content[is_fence])

  # Lines that belong to the paragraph that starts at the same index, or zero
  paragraph <- integer(length(lines))
  current <- 0L
  prose <- TRUE
  open_fence <- NA_character_

  is_item <- grepl("^\\s*([*+-]|[0-9]+[.)])\\s", content)
  is_split <- logical(length(lines))

  for (i in seq_along(lines)) {
    if (!is.na(tag[[i]])) {
      prose <- tag[[i]] %in% parens_prose_tags
      open_fence <- NA_character_
      current <- i
    } else if (!is.na(open_fence)) {
      # The closing fence uses the same character and is at least as long
      if (!is.na(fence[[i]]) && startsWith(fence[[i]], open_fence)) {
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
    } else if (is_item[[i]]) {
      # A list item starts a paragraph of its own, so that the words of its neighbors are not taken for its context
      current <- i
      is_split[[i]] <- TRUE
    }

    if (prose) {
      paragraph[[i]] <- current
    }
  }

  for (start in setdiff(unique(paragraph), 0L)) {
    idx <- which(paragraph == start)
    # Indented code block or HTML block.
    # This also skips a paragraph that continues a list item after a blank line with four or more columns of indentation.
    if (is.na(tag[[start]]) && !is_split[[start]] && grepl("^ {4}|^ *\t|^\\s*<", content[[start]])) {
      next
    }
    new <- add_parens_paragraph(paste(lines[idx], collapse = "\n"), functions)
    lines[idx] <- strsplit(paste0(new, "\n"), "\n", fixed = TRUE)[[1]]
  }

  paste(lines, collapse = "\n")
}

# Words directly before a code span that mark it as something other than a call:
# a noun or participle that introduces the name of a class, a column, an argument, a default or another object.
# An article, alone or with one more word as in "a base `data.frame`", is handled in `parens_before_rx`.
parens_before_words <- c(
  "instance of", "instances of", "subclass of", "subclasses of", "default", "defaults", "default to", "defaults to",
  "class", "classes", "subclass", "subclasses", "type", "types",
  "column", "columns", "variable", "variables", "object", "objects",
  "argument", "arguments", "parameter", "parameters", "option", "options",
  "field", "fields", "slot", "slots", "element", "elements", "component", "components",
  "attribute", "attributes", "value", "values", "name", "names", "called", "named"
)

# Nouns directly after a code span that mark it as a class or another object.
# "list" is left out, because it also reads as a verb, as in "`fun` lists the files".
# The plural forms are in `parens_after_plurals`.
parens_after_words <- c(
  "object", "class", "subclass", "instance", "column", "variable",
  "argument", "parameter", "option", "field", "slot", "element", "component", "attribute", "value",
  "tibble", "data frame", "data.frame", "vector"
)

# Plural nouns directly after a code span mark it as a class or another object, too, whatever follows.
parens_after_plurals <- c(
  "objects", "classes", "subclasses", "instances", "columns", "variables",
  "arguments", "parameters", "options", "fields", "slots", "elements", "components", "attributes", "values",
  "tibbles", "data frames", "data.frames", "vectors"
)

# The exception: these plurals are also transitive verbs, as in "`fun` values the first match".
# Directly before one of the determiners below they are read as a verb, and do not block.
# Determiners that also start a clause after a noun, such as "that", "all", "each" or "no", are left out.
parens_after_verbs <- c("classes", "subclasses", "fields", "slots", "attributes", "values", "vectors")

parens_after_determiners <- c("the", "a", "an", "its", "their", "every", "this", "these", "those")

# A link, one of the words above, or an article with at most one more word.
# That word does not end a sentence and is not a list marker.
parens_before_rx <- paste0(
  "\\[$|(?i)(^|[^[:alnum:]._])(",
  paste(gsub(" ", "\\s+", parens_before_words, fixed = TRUE), collapse = "|"),
  "|an?(\\s+[[:alnum:]_][[:alnum:]_-]*([.][[:alnum:]_]+)*)?)\\s+$"
)

# A link, a call, an extraction, an assignment, a namespace or a suffix as in "`n`s", or one of the words above
parens_after_rx <- paste0(
  "^\\]|^[(]|^[$@[]|^\\s*<-(?!>)|^::|^[[:alnum:]_]|(?i)^\\s+(",
  paste(gsub(" ", "\\s+", gsub(".", "[.]", parens_after_words, fixed = TRUE), fixed = TRUE), collapse = "|"),
  ")(?![[:alnum:]_]|[.][[:alnum:]])|(?i)^\\s+(",
  paste(
    gsub(" ", "\\s+", gsub(".", "[.]", setdiff(parens_after_plurals, parens_after_verbs), fixed = TRUE), fixed = TRUE),
    collapse = "|"
  ),
  ")(?![[:alnum:]_]|[.][[:alnum:]])|(?i)^\\s+(",
  paste(parens_after_verbs, collapse = "|"),
  ")(?![[:alnum:]_]|[.][[:alnum:]])(?!\\s+(",
  paste(parens_after_determiners, collapse = "|"),
  ")(?![[:alnum:]_.]))"
)

# Joins the lines of a paragraph, dropping the roxygen2 comment prefix
parens_context <- function(text) {
  gsub("\n\\s*#+' ?", " ", text)
}

# The prose before a code span, without a leading tag and the name it documents
parens_before <- function(text) {
  text <- sub("^\\s*(#+' ?)?\\s*@(param|field|slot|describeIn)[ \t]+\\S+", "", text)
  text <- sub("^\\s*(#+' ?)?\\s*@[[:alnum:]]+", "", text)
  parens_context(text)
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
      before <- parens_before(substr(text, 1L, starts[[i]] - 1L))
      after <- parens_context(substr(text, starts[[j]] + 1L, nchar(text)))
      if (
        grepl(rx, code, perl = TRUE) &&
          code %in% functions &&
          !grepl(parens_before_rx, before, perl = TRUE) &&
          !grepl(parens_after_rx, after, perl = TRUE)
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
    parse_data = utils::getParseData(exprs),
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

# The arguments of the functions that the roxygen2 block spanning the lines from `start` to `end` may document:
# the first function literal after the block in the next top-level expression,
# and in each top-level expression that encloses the block, such as a function with inline blocks or a class definition.
# The arguments of an enclosing function are included too.
block_formals <- function(defs, start, end) {
  pd <- defs$parse_data
  if (is.null(pd)) {
    return(character())
  }

  after <- which(defs$start > end)[1]
  around <- which(defs$start <= start & defs$end >= end)
  is_function <- pd$token == "FUNCTION" | pd$text == "\\"

  parents <- integer()
  for (k in c(after[!is.na(after)], around)) {
    candidates <- which(is_function & pd$line1 > end & pd$line1 <= defs$end[[k]])
    if (length(candidates) > 0) {
      first <- candidates[order(pd$line1[candidates], pd$col1[candidates])[1]]
      parents <- c(parents, pd$parent[[first]])
    }
  }

  c(
    pd$text[pd$token == "SYMBOL_FORMALS" & pd$parent %in% parents],
    unlist(defs$formals[around])
  )
}
