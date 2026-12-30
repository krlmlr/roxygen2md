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
  # The pattern is ASCII, and matching bytes does not warn about text in an unknown encoding
  !is.na(text) & grepl(rd_list_rx(), text, useBytes = TRUE)
}

rd_list_rx <- function() {
  "\\\\(itemize|enumerate)\\{"
}

convert_lists_one <- function(text) {
  if (!has_rd_list(text) || !validUTF8(text)) {
    return(text)
  }

  # Windows line endings are restored if something was converted and all line endings were such,
  # mixed line endings become Unix line endings.
  if (grepl("\r\n", text, fixed = TRUE)) {
    unix_text <- gsub("\r\n", "\n", text, fixed = TRUE)
    if (grepl("\r", unix_text, fixed = TRUE)) {
      return(text)
    }
    new_text <- convert_lists_one(unix_text)
    if (identical(new_text, unix_text)) {
      return(text)
    }
    if (grepl("(^|[^\r])\n", text)) {
      return(new_text)
    }
    return(gsub("\n", "\r\n", new_text, fixed = TRUE))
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
  # With `@noMd`, the block is not Markdown
  if (any(grepl("^[ \t]*@noMd([ \t]|$)", lines))) {
    return(NULL)
  }

  parts <- split_at_lists(text, mask_code(lines), roxy = roxy)
  if (!parts$converted) {
    return(NULL)
  }

  split_lines(paste(assemble_lines(parts$pieces)$text, collapse = "\n"))
}

# Code is not Rd: examples, usage, raw Rd, evaluated code, fenced code blocks, and code spans
# are never converted, and braces in them do not count.
# Returns the text with all characters in code replaced by `x`, whitespace is kept.
# All positions are found in this mask and applied to the text.
mask_code <- function(lines) {
  is_tag <- grepl("^[ \t]*@[A-Za-z]", lines)
  is_examples_tag <- grepl("^[ \t]*@(examples|examplesIf|usage|rawRd|evalRd|eval)([ \t]|$)", lines)
  section <- cumsum(is_tag)
  in_examples <- c(FALSE, is_examples_tag[is_tag])[section + 1L] & !is_tag

  # A fence is closed by a fence of the same character that is at least as long,
  # and at the latest by the next tag.
  in_fence <- logical(length(lines))
  section_end <- cumsum(rle(section)$lengths)[section - section[[1]] + 1L]
  fence <- regmatches(lines, regexpr("^[ \t]*(`{3,}|~{3,})", lines))
  fence <- sub("^[ \t]*", "", fence)
  fence_lines <- which(grepl("^[ \t]*(`{3,}|~{3,})", lines))
  open <- 0L
  for (i in seq_along(fence_lines)) {
    line <- fence_lines[[i]]
    if (in_examples[[line]]) {
      next
    }
    if (open > 0L && section[[fence_lines[[open]]]] != section[[line]]) {
      in_fence[fence_lines[[open]]:section_end[[fence_lines[[open]]]]] <- TRUE
      open <- 0L
    }
    if (open == 0L) {
      open <- i
    } else if (startsWith(fence[[i]], fence[[open]]) && grepl("^[ \t]*[`~]+[ \t]*$", lines[[line]])) {
      in_fence[fence_lines[[open]]:line] <- TRUE
      open <- 0L
    }
  }
  if (open > 0L) {
    in_fence[fence_lines[[open]]:section_end[[fence_lines[[open]]]]] <- TRUE
  }

  # Code can start on the line of the tag
  tag <- regmatches(lines[is_examples_tag], regexpr("^[ \t]*@[A-Za-z]+", lines[is_examples_tag]))
  rest <- substr(lines[is_examples_tag], nchar(tag) + 1L, nchar(lines[is_examples_tag]))
  lines[is_examples_tag] <- paste0(tag, gsub("[^ \t]", "x", rest))

  code <- in_examples | in_fence
  lines[code] <- gsub("[^ \t]", "x", lines[code])
  code <- code | is_examples_tag

  span <- which(!code & grepl("`", lines, fixed = TRUE))
  if (length(span) > 0) {
    match <- gregexpr("(?<!`)(`+)(?!`).*?(?<!`)\\1(?!`)", lines[span], perl = TRUE)
    regmatches(lines[span], match) <- map(regmatches(lines[span], match), function(x) gsub("[^ \t]", "x", x))
  }

  paste(lines, collapse = "\n")
}

# Finds the lists at brace depth zero in `text` and renders them.
#
# `mask` is `text` after `mask_code()`.
# `indent` is the indentation of the lists, `NULL` to derive it from the text.
# `roxy` and `no_blank` say if the text is a roxygen comment,
# and if blank lines must not be added, `NULL` to derive the latter from the text.
# Returns the pieces of the text, alternating between character strings (unchanged text)
# and lists with components `lines` and `indent` (a rendered list),
# and two flags: `converted` if at least one list was rendered,
# and `leftover` if at least one list was left alone.
split_at_lists <- function(text, mask, indent = NULL, roxy = FALSE, no_blank = NULL) {
  unchanged <- list(pieces = list(text), converted = FALSE, leftover = TRUE)

  braces <- scan_braces(mask)
  if (!braces$balanced) {
    # Which braces belong together is anyone's guess
    return(unchanged)
  }

  match <- gregexpr(rd_list_rx(), mask)[[1]]
  starts <- as.integer(match)
  lengths <- attr(match, "match.length")
  if (starts[[1]] < 0L) {
    unchanged$leftover <- FALSE
    return(unchanged)
  }

  lines <- get_line_info(text, mask, roxy)
  n <- nchar(text)

  pieces <- list()
  converted <- FALSE
  leftover <- FALSE
  pos <- 1L
  skip <- 1L
  # Kind and marker of the last rendered list
  last_ordered <- NA
  last_alternate <- FALSE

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
    # Lists inside a list that is left alone are left alone too
    skip <- close + 1L

    line <- findInterval(start, lines$start)
    last_line <- findInterval(close, lines$start)
    after <- c(substr(text, close + 1L, lines$end[[last_line]]), lines$text[-seq_len(last_line)])

    list_indent <- indent %||% lines$list_indent[[line]]
    # roxygen2 treats the first line of a tag apart from the others: it takes off its indentation,
    # and that of the other lines only as far as all of them share it, blank lines included.
    # A list that opens a tag is therefore only safe right after the prefix.
    opens_tag <- roxy && lines$opens_tag[[line]] && is_blank(substr(text, lines$start[[line]], start - 1L))
    if (opens_tag) {
      list_indent <- " "
    }
    list_no_blank <- no_blank %||% (roxy && lines$intro_head[[line]])

    # A Markdown list next to the list would be merged with it,
    # other Markdown blocks after the list could change its meaning.
    # Text after the list that is indented like the text of an item would become part of the last item,
    # text after the list on the same line is safe because it is moved to the indentation of the list.
    # After a blank line, only a list is a problem.
    next_line <- which(!is_blank(after))[1]
    next_text <- after[next_line]
    # Text before the list that is code in Markdown is not the place for a list,
    # unless it is inside braces and therefore not text of its own.
    too_deep <- (!opens_tag && lines$list_too_deep[[line]]) ||
      (lines$previous_too_deep[[line]] && braces$depth[[lines$start[[lines$previous[[line]]]]]] == 0L)
    ok <-
      !(is.null(indent) && too_deep) &&
      !lines$after_md_item[[line]] &&
      !any(if (isTRUE(next_line > 2L)) is_md_item(next_text) else is_md_block(next_text), na.rm = TRUE) &&
      !(list_no_blank && is.null(no_blank) && needs_separator(after)) &&
      # A blank line in the title or the description ends it, in a list as anywhere else
      !(list_no_blank && grepl("\n[ \t]*\n", substr(text, open, close)))

    if (ok && is.null(indent) && is_blank(after[[1]]) && !is.na(next_text) && !grepl("^[ \t]*@[A-Za-z]", next_text)) {
      ok <- indent_width(line_indent(next_text)) - indent_width(list_indent) < 2L
    }

    # Two lists of the same kind that follow each other would be one list in Markdown,
    # a different marker keeps them apart.
    ordered <- (lengths[[i]] == nchar("\\enumerate{"))
    alternate <- identical(ordered, last_ordered) && !last_alternate && is_blank(substr(text, pos, start - 1L))

    rendered <- NULL
    if (ok) {
      rendered <- render_list(
        substr(text, open + 1L, close - 1L),
        substr(mask, open + 1L, close - 1L),
        ordered,
        alternate,
        list_indent,
        list_no_blank
      )
    }

    if (is.null(rendered)) {
      leftover <- TRUE
    } else {
      pieces[[length(pieces) + 1L]] <- substr(text, pos, start - 1L)
      pieces[[length(pieces) + 1L]] <- list(lines = rendered, indent = list_indent)
      converted <- TRUE
      pos <- close + 1L
      last_ordered <- ordered
      last_alternate <- alternate
    }
  }

  pieces[[length(pieces) + 1L]] <- substr(text, pos, n)

  list(pieces = pieces, converted = converted, leftover = leftover)
}

# What `split_at_lists()` needs to know about each line of the text, computed once:
#
# - `start`, `end`: the position of the first and of the last character.
# - `list_indent`: the indentation of a list that starts on the line.
#   It is that of the line, but a list that is indented by four or more columns
#   relative to the text before it would be parsed as a code block or as a continuation of the paragraph,
#   such a list takes the indentation of the text before it.
# - `list_too_deep`: if a list that starts on the line would be code in Markdown.
# - `previous`, `previous_too_deep`: the index of the last line with text before the line, zero if none,
#   and if that line is indented so much that it would be code in Markdown.
# - `intro_head`: if the line is part of the title or the description of a roxygen comment,
#   which are the first two paragraphs before the first tag.
#   A blank line added there would move the text after it to the next section.
# - `opens_tag`: if the line is the first line with text of a roxygen tag or of the block.
# - `after_md_item`: if the text before the line, since the last tag, has what looks like a Markdown list item.
get_line_info <- function(text, mask, roxy) {
  lines <- split_lines(text)
  n <- length(lines)
  end <- cumsum(nchar(lines) + 1L) - 1L
  start <- end - nchar(lines) + 1L

  filled <- !is_blank(lines)
  indent <- line_indent(lines)

  # Index of the last line with text before each line, zero if none
  previous <- c(0L, cummax(ifelse(filled, seq_len(n), 0L)))[seq_len(n)]
  previous_indent <- c("", indent)[previous + 1L]
  too_deep <- previous > 0L & indent_width(indent) - indent_width(previous_indent) >= 4L

  list_indent <- ifelse(too_deep, previous_indent, indent)

  # Markdown also reads text as code that is indented by four or more columns overall.
  # The least indented line shows where the text starts.
  base <- min(indent_width(indent[filled]), Inf)
  if (roxy) {
    # roxygen2 takes one space off after the prefix, more than that is indentation
    base <- min(base, 1L)
  }
  list_too_deep <- indent_width(list_indent) - base >= 4L
  previous_too_deep <- previous > 0L & indent_width(previous_indent) - base >= 4L

  mask_lines <- split_lines(mask)
  is_tag <- grepl("^[ \t]*@[A-Za-z]", mask_lines)
  # A tag with nothing but an optional name on its line
  is_bare_tag <- grepl("^[ \t]*@[A-Za-z0-9]+([ \t]+[^ \t]+)?[ \t]*$", lines)
  is_item <- is_md_item(mask_lines)
  # Items before each line, less those before the first line of its section
  section <- cumsum(is_tag)
  n_items_before <- cumsum(is_item) - is_item
  n_items_before <- n_items_before - n_items_before[match(section, section)]
  n_paragraphs <- cumsum(diff(c(FALSE, filled)) == 1L)

  list(
    text = lines,
    start = start,
    end = end,
    list_indent = list_indent,
    list_too_deep = list_too_deep,
    previous = previous,
    previous_too_deep = previous_too_deep,
    intro_head = cumsum(is_tag) == 0L & n_paragraphs <= 2L,
    opens_tag = c(TRUE, is_bare_tag)[previous + 1L],
    after_md_item = n_items_before > 0L
  )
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
render_list <- function(body, mask, ordered, alternate, indent, no_blank) {
  # A roxygen tag inside a list means that the braces match by accident
  if (grepl("(^|\n)[ \t]*@[A-Za-z]", mask)) {
    return(NULL)
  }

  braces <- scan_braces(mask)

  # Changing the indentation would change text that is kept as is
  verbatim_rx <- "\\\\(preformatted|verb|code|samp|kbd|eqn|deqn|out|dontrun|donttest|dontshow|testonly)\\{"
  verbatim <- gregexpr(verbatim_rx, mask)[[1]]
  for (i in which(verbatim > 0L)) {
    open <- verbatim[[i]] + attr(verbatim, "match.length")[[i]] - 1L
    close <- find_closing_brace(braces, open)
    if (!is.na(close) && !braces$escaped[[verbatim[[i]]]] && grepl("\n", substr(mask, open, close), fixed = TRUE)) {
      return(NULL)
    }
  }

  starts <- as.integer(gregexpr("\\\\item(?![A-Za-z])", mask, perl = TRUE)[[1]])
  starts <- starts[starts > 0L]
  starts <- starts[!braces$escaped[starts] & braces$depth[starts] == 0L]

  if (length(starts) == 0) {
    return(NULL)
  }
  if (!is_blank(substr(mask, 1L, starts[[1]] - 1L))) {
    return(NULL)
  }

  starts <- starts + nchar("\\item")
  ends <- c(starts[-1] - nchar("\\item") - 1L, nchar(mask))
  out <- vector("list", length(starts))

  for (i in seq_along(starts)) {
    range <- get_item_range(substr(mask, starts[[i]], ends[[i]]))
    if (is.null(range)) {
      return(NULL)
    }
    range <- range + starts[[i]] - 1L

    if (ordered) {
      marker <- paste0(i, if (alternate) ") " else ". ")
    } else {
      marker <- if (alternate) "- " else "* "
    }
    lines <- render_item(
      paste0(substr(body, range[[1]], range[[2]]), substr(body, range[[3]], range[[4]])),
      paste0(substr(mask, range[[1]], range[[2]]), substr(mask, range[[3]], range[[4]])),
      marker,
      indent,
      last = (i == length(starts)),
      no_blank = no_blank
    )
    if (is.null(lines)) {
      return(NULL)
    }
    out[[i]] <- lines
  }

  unlist(out)
}

# Finds the text of an item in what follows `\item`,
# both for `\item text` and for `\item{text}`.
# Returns the first and the last position of the text,
# and of the whitespace after the closing brace for `\item{text}`.
# Returns `NULL` for everything else, in particular for `\item{term}{definition}` and `\item[label]`.
get_item_range <- function(text) {
  if (startsWith(text, "[") || is_blank(text)) {
    return(NULL)
  }

  n <- nchar(text)
  open <- attr(regexpr("^[ \t\n]*", text), "match.length") + 1L
  if (substr(text, open, open) != "{") {
    return(c(1L, n, n + 1L, n))
  }

  close <- find_closing_brace(scan_braces(text), open)
  if (is.na(close) || !is_blank(substr(text, close + 1L, n))) {
    return(NULL)
  }

  inner <- sub("[ \t\n]+$", "", substr(text, open + 1L, close - 1L))
  if (inner == "") {
    return(NULL)
  }

  c(open + 1L, open + nchar(inner), close + 1L, n)
}

render_item <- function(content, mask, marker, indent, last, no_blank) {
  # What follows the last line break belongs to the line of the next item or of the closing brace.
  # Blank lines between items are kept.
  trailing_rx <- if (last) "[ \t\n]+$" else "\n[ \t]*$"
  content <- sub(trailing_rx, "", content)
  mask <- sub(trailing_rx, "", mask)

  child_indent <- paste0(indent, strrep(" ", nchar(marker)))

  parts <- split_at_lists(content, mask, child_indent, no_blank = no_blank)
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
  rest_text <- substr(rest_text, nchar(common) + 1L, nchar(rest_text))
  first_text <- trimws(text[[1]], whitespace = "[ \t]")

  # Text after a nested list that is indented like the text of its items would become part of its last item
  filled <- which(!is_blank(text))
  after_list <- filled[-1][fixed[filled[-length(filled)]] & !fixed[filled[-1]]]
  if (any(indent_width(line_indent(rest_text[match(after_list, which(rest))])) >= 2L)) {
    return(NULL)
  }

  # Text that would start a new block in Markdown cannot be copied
  after_blank <- c(FALSE, is_blank(text[-length(text)]))[rest]
  if (any(is_md_block(c(first_text, rest_text))) || any(after_blank & indent_width(line_indent(rest_text)) >= 4L)) {
    return(NULL)
  }

  rest_text <- paste0(child_indent, rest_text)
  rest_text[is_blank(rest_text)] <- ""

  text[[1]] <- paste0(indent, marker, first_text)
  text[rest] <- rest_text
  text
}

# Does a line start with a Markdown list marker?
is_md_item <- function(line) {
  grepl("^[ \t]*([-*+]|[0-9]+[.)])([ \t]|$)", line)
}

# Would a line that follows text be more than text in Markdown?
# This is the case for list items, headings, block quotes, rules, heading underlines, code fences,
# tables, and HTML.
is_md_block <- function(line) {
  is_md_item(line) |
    grepl("^[ \t]*(#{1,6}([ \t]|$)|>|```|~~~|=+[ \t]*$|-+[ \t]*$|[|])", line) |
    grepl("^[ \t]*<([!?]|/?[A-Za-z][A-Za-z0-9-]*([ \t>]|/>|$))", line) |
    grepl("^[ \t]*([-*_])([ \t]*\\1){2,}[ \t]*$", line)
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
# if it is escaped by a backslash, and the position of the closing brace for an opening brace.
# `balanced` is `TRUE` if all braces have a partner.
scan_braces <- function(text) {
  chars <- strsplit(text, "", fixed = TRUE)[[1]]
  is_special <- chars %in% c("\\", "{", "}")
  special <- which(is_special)
  escaped <- logical(length(chars))
  partner <- rep(NA_integer_, length(chars))

  # Brace depth after each special character, the open braces are on a stack
  after <- integer(length(special))
  stack <- integer(length(special))
  current <- 0L
  balanced <- TRUE
  escape_pos <- -1L

  for (i in seq_along(special)) {
    pos <- special[[i]]
    if (escape_pos == pos - 1L) {
      escaped[[pos]] <- TRUE
    } else if (chars[[pos]] == "\\") {
      escape_pos <- pos
    } else if (chars[[pos]] == "{") {
      current <- current + 1L
      stack[[current]] <- pos
    } else if (current > 0L) {
      partner[[stack[[current]]]] <- pos
      current <- current - 1L
    } else {
      balanced <- FALSE
    }
    after[[i]] <- current
  }

  n_special_before <- cumsum(is_special) - is_special
  depth <- c(0L, after)[n_special_before + 1L]

  list(depth = depth, escaped = escaped, partner = partner, balanced = balanced && current == 0L)
}

# Returns the position of the brace that closes the brace at `open`, or `NA`
find_closing_brace <- function(braces, open) {
  braces$partner[[open]]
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
