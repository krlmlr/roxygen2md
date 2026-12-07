# Conversion of `\itemize{}` and `\enumerate{}` to Markdown lists.
#
# Unlike the other rules, this one cannot be expressed as a regular expression:
# lists nest, and their items span several lines.
# The text is scanned for balanced braces instead.
# A list is converted as a whole or not at all.

convert_lists <- function(text) {
  vapply(text, convert_lists_one, character(1), USE.NAMES = FALSE)
}

has_rd_list <- function(text) {
  !is.na(text) & grepl(rd_list_rx(), text)
}

rd_list_rx <- function() {
  "\\\\(itemize|enumerate)\\{"
}

convert_lists_one <- function(text) {
  if (!has_rd_list(text)) {
    return(text)
  }

  # Roxygen comments are converted per run of lines that share the same prefix,
  # the prefix is taken off before the conversion and put back afterwards.
  lines <- split_lines(text)
  prefix <- regmatches(lines, regexpr("^[ \t]*#+'", lines))
  has_prefix <- grepl("^[ \t]*#+'", lines)
  all_prefix <- rep("", length(lines))
  all_prefix[has_prefix] <- prefix
  content <- substr(lines, nchar(all_prefix) + 1L, nchar(lines))

  runs <- rle(all_prefix)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1L

  new_lines <- map(seq_along(ends), function(i) {
    idx <- seq.int(starts[[i]], ends[[i]])
    new_content <- convert_lists_in_lines(content[idx], roxy = (runs$values[[i]] != ""))
    if (is.null(new_content)) {
      return(lines[idx])
    }
    paste0(runs$values[[i]], new_content)
  })

  paste(unlist(new_lines), collapse = "\n")
}

# Returns `NULL` if nothing was converted
convert_lists_in_lines <- function(lines, roxy) {
  text <- paste(lines, collapse = "\n")
  if (!has_rd_list(text)) {
    return(NULL)
  }

  parts <- split_at_lists(text, roxy = roxy)
  if (!parts$converted) {
    return(NULL)
  }

  split_lines(paste(assemble_lines(parts$pieces)$text, collapse = "\n"))
}

# Finds the lists at brace depth zero in `text` and renders them.
#
# `indent` is the indentation of the lists, `NULL` to derive it from the text.
# `roxy` and `no_blank` say if the text is a roxygen comment,
# and if blank lines must not be added, `NULL` to derive the latter from the text.
# Returns the pieces of the text, alternating between character strings (unchanged text)
# and lists with components `lines` and `indent` (a rendered list),
# and two flags: `converted` if at least one list was rendered,
# and `leftover` if at least one list was left alone.
split_at_lists <- function(text, indent = NULL, roxy = FALSE, no_blank = NULL) {
  braces <- scan_braces(text)
  match <- gregexpr(rd_list_rx(), text)[[1]]
  starts <- as.integer(match)
  lengths <- attr(match, "match.length")

  pieces <- list()
  converted <- FALSE
  leftover <- FALSE
  pos <- 1L
  skip <- 1L

  for (i in seq_along(starts)) {
    start <- starts[[i]]
    if (start < skip || braces$escaped[[start]]) {
      next
    }

    open <- start + lengths[[i]] - 1L
    close <- NA_integer_
    if (braces$depth[[start]] == 0L) {
      close <- find_closing_brace(braces, open)
    }
    if (is.na(close)) {
      leftover <- TRUE
      next
    }

    before <- substr(text, 1L, start - 1L)
    list_indent <- indent %||% find_list_indent(before)
    list_no_blank <- no_blank %||% (roxy && is_intro_head(before))
    ordered <- (lengths[[i]] == nchar("\\enumerate{"))
    lines <- render_list(substr(text, open + 1L, close - 1L), ordered, list_indent, list_no_blank)

    if (list_no_blank && is.null(no_blank) && needs_separator(split_lines(substr(text, close + 1L, nchar(text))))) {
      lines <- NULL
    }

    if (is.null(lines)) {
      leftover <- TRUE
    } else {
      pieces <- c(
        pieces,
        list(substr(text, pos, start - 1L)),
        list(list(lines = lines, indent = list_indent))
      )
      converted <- TRUE
      pos <- close + 1L
    }
    # Lists inside a list that is left alone are left alone too
    skip <- close + 1L
  }

  pieces <- c(pieces, list(substr(text, pos, nchar(text))))

  list(pieces = pieces, converted = converted, leftover = leftover)
}

# The indentation of a list is that of the line it starts on.
# A list that is indented by four or more columns relative to the text before it
# would be parsed as a code block or as a continuation of the paragraph,
# such a list takes the indentation of the text before it.
find_list_indent <- function(before) {
  lines <- split_lines(before)
  indent <- line_indent(lines[[length(lines)]])

  previous <- lines[-length(lines)]
  previous <- previous[!is_blank(previous)]
  if (length(previous) > 0) {
    previous_indent <- line_indent(previous[[length(previous)]])
    if (indent_width(indent) - indent_width(previous_indent) >= 4L) {
      indent <- previous_indent
    }
  }

  indent
}

# In a roxygen comment, the paragraphs before the first tag are the title, the description, and the details.
# A blank line added to the title or to the description would move the text after it to the next section.
is_intro_head <- function(before) {
  lines <- split_lines(before)
  if (any(grepl("^[ \t]*@[A-Za-z]", lines))) {
    return(FALSE)
  }

  filled <- !is_blank(lines)
  filled[[length(filled)]] <- TRUE
  n_paragraphs <- sum(diff(c(FALSE, filled)) == 1L)
  n_paragraphs <= 2L
}

# Text that follows a list must be separated by a blank line,
# it would be part of the last item otherwise.
# `lines` is the text after the list, starting with the remainder of the last line of the list.
needs_separator <- function(lines) {
  if (!is_blank(lines[[1]])) {
    return(TRUE)
  }
  length(lines) > 1 && !is_blank(lines[[2]]) && !grepl("^[ \t]*@[A-Za-z]", lines[[2]])
}

# Renders the body of a list as Markdown lines, returns `NULL` if the body is not understood
render_list <- function(body, ordered, indent, no_blank) {
  # A roxygen tag inside a list means that the braces match by accident
  if (grepl("(^|\n)[ \t]*@[A-Za-z]", body)) {
    return(NULL)
  }

  braces <- scan_braces(body)
  starts <- as.integer(gregexpr("\\\\item(?![A-Za-z])", body, perl = TRUE)[[1]])
  starts <- starts[starts > 0L]
  starts <- starts[!braces$escaped[starts] & braces$depth[starts] == 0L]

  if (length(starts) == 0) {
    return(NULL)
  }
  if (!is_blank(substr(body, 1L, starts[[1]] - 1L))) {
    return(NULL)
  }

  ends <- c(starts[-1] - 1L, nchar(body))
  out <- character()

  for (i in seq_along(starts)) {
    content <- get_item_content(substr(body, starts[[i]] + nchar("\\item"), ends[[i]]))
    if (is.null(content)) {
      return(NULL)
    }

    marker <- if (ordered) paste0(i, ". ") else "* "
    lines <- render_item(content, marker, indent, last = (i == length(starts)), no_blank = no_blank)
    if (is.null(lines)) {
      return(NULL)
    }
    out <- c(out, lines)
  }

  out
}

# Extracts the text of an item from what follows `\item`,
# both for `\item text` and for `\item{text}`.
# Returns `NULL` for everything else, in particular for `\item{term}{definition}` and `\item[label]`.
get_item_content <- function(text) {
  if (startsWith(text, "[")) {
    return(NULL)
  }

  trimmed <- sub("^[ \t\n]+", "", text)
  if (startsWith(trimmed, "{")) {
    close <- find_closing_brace(scan_braces(trimmed), 1L)
    if (is.na(close)) {
      return(NULL)
    }

    after <- substr(trimmed, close + 1L, nchar(trimmed))
    if (!is_blank(after)) {
      return(NULL)
    }

    inner <- sub("[ \t\n]+$", "", substr(trimmed, 2L, close - 1L))
    text <- paste0(inner, after)
  }

  if (is_blank(text)) {
    return(NULL)
  }

  text
}

render_item <- function(content, marker, indent, last, no_blank) {
  # What follows the last line break belongs to the line of the next item or of the closing brace.
  # Blank lines between items are kept.
  if (last) {
    content <- sub("[ \t\n]+$", "", content)
  } else {
    content <- sub("\n[ \t]*$", "", content)
  }

  child_indent <- paste0(indent, strrep(" ", nchar(marker)))

  parts <- split_at_lists(content, child_indent, no_blank = no_blank)
  if (parts$leftover) {
    return(NULL)
  }

  lines <- assemble_lines(parts$pieces)
  if (no_blank && lines$separated) {
    return(NULL)
  }
  text <- lines$text
  fixed <- lines$fixed

  first <- which(fixed | !is_blank(text))[[1]]
  if (fixed[[first]]) {
    # An item that starts with a nested list
    return(NULL)
  }
  text <- text[first:length(text)]
  fixed <- fixed[first:length(fixed)]

  # Continuation lines are aligned with the text of the first line,
  # the indentation relative to each other is kept.
  rest <- !fixed
  rest[[1]] <- FALSE
  rest_text <- sub("[ \t]+$", "", text[rest])
  common <- common_indent(rest_text)
  rest_text <- paste0(child_indent, substr(rest_text, nchar(common) + 1L, nchar(rest_text)))
  rest_text[is_blank(rest_text)] <- ""

  text[[1]] <- paste0(indent, marker, trimws(text[[1]], whitespace = "[ \t]"))
  text[rest] <- rest_text
  text
}

# Turns the output of `split_at_lists()` into lines.
# `fixed` is `TRUE` for the lines that are part of a rendered list or that follow from one,
# `separated` is `TRUE` if a blank line was added after a list.
assemble_lines <- function(pieces) {
  text <- character()
  fixed <- logical()
  separated <- FALSE
  indent <- NULL

  for (piece in pieces) {
    if (is.list(piece)) {
      # Text before the list on the same line gets a line of its own
      n <- length(text)
      if (n > 0 && is_blank(text[[n]])) {
        text <- text[-n]
        fixed <- fixed[-n]
      } else if (n > 0) {
        text[[n]] <- sub("[ \t]+$", "", text[[n]])
      }

      text <- c(text, piece$lines)
      fixed <- c(fixed, rep(TRUE, length(piece$lines)))
      indent <- piece$indent
    } else {
      new_text <- split_lines(piece)
      new_fixed <- rep(FALSE, length(new_text))

      if (!is.null(indent)) {
        separate <- needs_separator(new_text)
        separated <- separated || separate

        if (is_blank(new_text[[1]])) {
          new_text <- new_text[-1]
          new_fixed <- new_fixed[-1]
        } else {
          new_text[[1]] <- paste0(indent, sub("^[ \t]+", "", new_text[[1]]))
          new_fixed[[1]] <- TRUE
        }

        if (separate) {
          new_text <- c("", new_text)
          new_fixed <- c(TRUE, new_fixed)
        }
      }

      text <- c(text, new_text)
      fixed <- c(fixed, new_fixed)
      indent <- NULL
    }
  }

  list(text = text, fixed = fixed, separated = separated)
}

# For each character of `text`: the brace depth before it,
# and if it is escaped by a backslash.
scan_braces <- function(text) {
  chars <- strsplit(text, "", fixed = TRUE)[[1]]
  is_special <- chars %in% c("\\", "{", "}")
  special <- which(is_special)
  escaped <- logical(length(chars))

  # Brace depth after each special character
  after <- integer(length(special))
  current <- 0L
  escape_pos <- -1L

  for (i in seq_along(special)) {
    pos <- special[[i]]
    if (escape_pos == pos - 1L) {
      escaped[[pos]] <- TRUE
    } else if (chars[[pos]] == "\\") {
      escape_pos <- pos
    } else if (chars[[pos]] == "{") {
      current <- current + 1L
    } else {
      # Stray closing braces do not affect what comes after them
      current <- max(current - 1L, 0L)
    }
    after[[i]] <- current
  }

  n_special_before <- cumsum(is_special) - is_special
  depth <- c(0L, after)[n_special_before + 1L]

  list(chars = chars, depth = depth, escaped = escaped)
}

# Returns the position of the brace that closes the brace at `open`, or `NA`
find_closing_brace <- function(braces, open) {
  n <- length(braces$chars)
  if (open >= n) {
    return(NA_integer_)
  }

  idx <- seq.int(open + 1L, n)
  target <- braces$depth[[open]] + 1L
  close <- idx[braces$chars[idx] == "}" & !braces$escaped[idx] & braces$depth[idx] == target]
  if (length(close) == 0) {
    return(NA_integer_)
  }
  close[[1]]
}

# Like `strsplit()`, but keeps a trailing empty line and returns one line for an empty string
split_lines <- function(text) {
  strsplit(paste0(text, "\n"), "\n", fixed = TRUE)[[1]]
}

is_blank <- function(text) {
  !grepl("[^ \t\n]", text)
}

line_indent <- function(line) {
  regmatches(line, regexpr("^[ \t]*", line))
}

indent_width <- function(indent) {
  nchar(gsub("\t", "    ", indent, fixed = TRUE))
}

# The longest whitespace prefix shared by all non-blank lines
common_indent <- function(lines) {
  lines <- lines[!is_blank(lines)]
  if (length(lines) == 0) {
    return("")
  }

  indents <- line_indent(lines)
  common <- indents[[which.min(nchar(indents))]]
  while (!all(startsWith(indents, common))) {
    common <- substr(common, 1L, nchar(common) - 1L)
  }
  common
}
