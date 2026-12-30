# Conversion of `\itemize{}` and `\enumerate{}` to Markdown lists.
#
# Unlike the other rules, this one cannot be expressed as a regular expression:
# lists nest, and their items span several lines.
# The text is scanned for balanced braces instead.
#
# A list is converted as a whole or not at all,
# and it is left alone whenever roxygen2 could read the result differently from the original.
# Most of the code below decides that, the rendering itself is short:
#
# - `convert_lists_one()` splits the text into runs of lines with the same comment prefix.
# - `mask_code()` hides what is not Rd, so that only real markup and real braces are found.
# - `split_at_lists()` finds the lists and asks `is_list_convertible()` about their surroundings.
# - `render_list()` and `render_item()` write the Markdown, and call `split_at_lists()` for nested lists.
# - `assemble_lines()` puts the rendered lists back between the text around them.
#
# The rules rest on how roxygen2 and Markdown treat indentation:
#
# - roxygen2 takes the prefix and one space, if there is one, off each line.
#   A tag is only seen right after that.
# - roxygen2 takes the indentation off the first line of the block.
#   For a tag with a name and a description, such as `@param`, it does the same for the first line of the description,
#   and takes off the other lines of the description what all of them share, blank lines included.
#   The text of other tags, and of paragraphs after the first, keeps its indentation.
# - roxygen2 splits the text before the first tag into title, description and details at blank lines.
# - In Markdown, a line that is indented by four or more columns is code after a blank line,
#   and part of the paragraph before it otherwise.
#   A line that is indented by two or more columns beyond a list marker belongs to that item.

# Columns of indentation from which Markdown reads text as code, or as part of the paragraph before it
md_code_indent <- 4L

# Columns of indentation beyond a list marker from which Markdown reads text as part of the item
md_item_indent <- 2L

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

roxy_prefix_rx <- function() {
  "^[ \t]*#+'"
}

fence_rx <- function() {
  "^[ \t]*(`{3,}|~{3,})"
}

# Is the line the first line of a roxygen tag?
# roxygen2 only sees a tag right after the prefix and the one space it takes off.
is_tag_line <- function(line) {
  grepl("^[ \t]?@[A-Za-z]", line)
}

# Is the line a tag with a name and nothing else, such as `@param x`?
# roxygen2 reads the text of these tags differently, see `keeps_shape_in_name_tag()`.
is_name_only_tag <- function(line) {
  grepl("^[ \t]?@(param|field|slot|prop|describeIn|templateVar)[ \t]+(`[^`]*`|[^ \t]+)[ \t]*$", line)
}

# The indentation that is left of a line of a roxygen comment after the prefix and one space are taken off
roxy_indent_width <- function(line) {
  indent_width(line_indent(sub("^[ \t]", "", line)))
}

# Replaces everything but whitespace, so that positions and line breaks stay the same
mask_chars <- function(text) {
  gsub("[^ \t]", "x", text)
}

convert_lists_one <- function(text) {
  if (!has_rd_list(text) || !validUTF8(text)) {
    return(text)
  }

  if (grepl("\r\n", text, fixed = TRUE)) {
    return(convert_lists_crlf(text))
  }

  # Roxygen comments are converted per run of lines that share the same prefix,
  # the prefix is taken off before the conversion and put back afterwards.
  lines <- split_lines(text)
  has_prefix <- grepl(roxy_prefix_rx(), lines)
  prefix <- rep("", length(lines))
  prefix[has_prefix] <- regmatches(lines, regexpr(roxy_prefix_rx(), lines))
  content <- substr(lines, nchar(prefix) + 1L, nchar(lines))

  runs <- rle(prefix)
  run_ends <- cumsum(runs$lengths)
  run_starts <- run_ends - runs$lengths + 1L

  new_lines <- map(seq_along(run_ends), function(i) {
    idx <- seq.int(run_starts[[i]], run_ends[[i]])
    run_prefix <- runs$values[[i]]
    new_content <- convert_lists_in_lines(content[idx], roxy = (run_prefix != ""))
    if (is.null(new_content)) {
      return(lines[idx])
    }
    paste0(run_prefix, new_content)
  })

  paste(unlist(new_lines), collapse = "\n")
}

# Windows line endings are restored if something was converted and all line endings were such,
# mixed line endings become Unix line endings.
# A carriage return anywhere else is not understood, the text is left unchanged.
convert_lists_crlf <- function(text) {
  unix_text <- gsub("\r\n", "\n", text, fixed = TRUE)
  if (grepl("\r", unix_text, fixed = TRUE)) {
    return(text)
  }

  new_text <- convert_lists_one(unix_text)
  if (identical(new_text, unix_text)) {
    return(text)
  }

  has_unix_ending <- grepl("(^|[^\r])\n", text)
  if (has_unix_ending) {
    return(new_text)
  }
  gsub("\n", "\r\n", new_text, fixed = TRUE)
}

# Returns `NULL` if nothing was converted
convert_lists_in_lines <- function(lines, roxy) {
  text <- paste(lines, collapse = "\n")
  if (!has_rd_list(text)) {
    return(NULL)
  }
  # With `@noMd`, the block is not Markdown
  if (any(grepl("^[ \t]?@noMd([ \t]|$)", lines))) {
    return(NULL)
  }

  parts <- split_at_lists(text, mask_code(lines), top_level = TRUE, roxy = roxy)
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
  is_tag <- is_tag_line(lines)
  section <- cumsum(is_tag)
  # The last line of the section of each line: the ends of the runs of `section`, looked up by section.
  # `section` starts at zero if the first line is not a tag, and at one otherwise.
  section_end <- cumsum(rle(section)$lengths)[section - section[[1]] + 1L]

  is_code_tag <- grepl(
    "^[ \t]?@(examples|examplesIf|usage|rawRd|evalRd|eval|rawNamespace|evalNamespace)([ \t]|$)",
    lines
  )
  in_code_section <- c(FALSE, is_code_tag[is_tag])[section + 1L] & !is_tag

  # A fence is closed by a fence of the same character that is at least as long and has no text after it,
  # and at the latest by the next tag.
  is_fence <- grepl(fence_rx(), lines) & !in_code_section
  fence <- character(length(lines))
  fence[is_fence] <- sub("^[ \t]*", "", regmatches(lines[is_fence], regexpr(fence_rx(), lines[is_fence])))
  can_close <- grepl("^[ \t]*[`~]+[ \t]*$", lines)

  in_fence <- logical(length(lines))
  for (section_fences in split(which(is_fence), section[is_fence])) {
    opening <- 0L
    for (line in section_fences) {
      if (opening == 0L) {
        opening <- line
      } else if (startsWith(fence[[line]], fence[[opening]]) && can_close[[line]]) {
        in_fence[opening:line] <- TRUE
        opening <- 0L
      }
    }
    if (opening > 0L) {
      in_fence[opening:section_end[[opening]]] <- TRUE
    }
  }

  # Code can start on the line of the tag
  tag <- regmatches(lines[is_code_tag], regexpr("^[ \t]?@[A-Za-z]+", lines[is_code_tag]))
  after_tag <- substr(lines[is_code_tag], nchar(tag) + 1L, nchar(lines[is_code_tag]))
  lines[is_code_tag] <- paste0(tag, mask_chars(after_tag))

  is_code <- in_code_section | in_fence
  lines[is_code] <- mask_chars(lines[is_code])

  # Code spans, only those that start and end on the same line
  has_span <- which(!is_code & !is_code_tag & grepl("`", lines, fixed = TRUE))
  if (length(has_span) > 0) {
    spans <- gregexpr("(?<!`)(`+)(?!`).*?(?<!`)\\1(?!`)", lines[has_span], perl = TRUE)
    regmatches(lines[has_span], spans) <- map(regmatches(lines[has_span], spans), mask_chars)
  }

  paste(lines, collapse = "\n")
}

# Finds the lists at brace depth zero in `text` and renders them.
#
# `mask` is `text` after `mask_code()`.
# At the top level, `text` is a run of lines, and `roxy` says if they are from a roxygen comment.
# The indentation of each list, and if it is in the title or the description, then follow from the text.
# Below the top level, `text` is the text of an item, and `indent` and `in_intro` are those of its lists.
#
# Returns the pieces of the text, alternating between character strings (unchanged text)
# and lists with components `lines` and `indent` (a rendered list),
# and two flags: `converted` if at least one list was rendered,
# and `leftover` if at least one list was left alone.
split_at_lists <- function(text, mask, top_level, roxy = FALSE, indent = NULL, in_intro = FALSE) {
  unchanged <- list(pieces = list(text), converted = FALSE, leftover = TRUE)

  braces <- scan_braces(mask)
  if (!braces$balanced) {
    # Which braces belong together is anyone's guess
    return(unchanged)
  }

  found <- gregexpr(rd_list_rx(), mask)[[1]]
  list_starts <- as.integer(found)
  macro_widths <- attr(found, "match.length")
  if (list_starts[[1]] < 0L) {
    unchanged$leftover <- FALSE
    return(unchanged)
  }

  lines <- get_line_info(text, mask, roxy)

  pieces <- list()
  converted <- FALSE
  leftover <- FALSE
  # The text up to `text_start` is in `pieces`, the lists up to `search_start` have been dealt with
  text_start <- 1L
  search_start <- 1L
  # Kind and marker of the last rendered list
  last_ordered <- NA
  last_alternate <- FALSE

  for (i in seq_along(list_starts)) {
    list_start <- list_starts[[i]]
    if (list_start < search_start || braces$escaped[[list_start]]) {
      next
    }

    brace_open <- list_start + macro_widths[[i]] - 1L
    brace_close <- NA_integer_
    if (braces$depth[[list_start]] == 0L) {
      brace_close <- braces$partner[[brace_open]]
    }
    if (is.na(brace_close)) {
      leftover <- TRUE
      next
    }
    # Lists inside a list that is left alone are left alone too
    search_start <- brace_close + 1L

    line <- findInterval(list_start, lines$start)
    last_line <- findInterval(brace_close, lines$start)
    before_on_line <- substr(text, lines$start[[line]], list_start - 1L)
    # The text after the list, starting with the remainder of its last line
    after <- c(substr(text, brace_close + 1L, lines$end[[last_line]]), lines$text[-seq_len(last_line)])

    list_indent <- indent
    list_in_intro <- in_intro
    opens_name_tag <- FALSE
    opens_block <- FALSE
    if (top_level) {
      list_indent <- lines$list_indent[[line]]
      list_in_intro <- roxy && lines$in_intro[[line]]
    }
    if (top_level && roxy) {
      # roxygen2 takes the indentation off the first line of the block and of the text of a tag with a name.
      # A list there is only safe right after the prefix, and for the tag `keeps_shape_in_name_tag()` has more.
      opens_block <- lines$previous[[line]] == 0L && is_blank(before_on_line)
      opens_name_tag <- is_name_only_tag(before_on_line) ||
        (lines$follows_name_only_tag[[line]] && is_blank(before_on_line))
      # roxygen2 takes one space off each line that has one.
      # Flush against the prefix, a list would lose its shape, as its other lines are indented.
      if (opens_block || opens_name_tag || list_indent == "") {
        list_indent <- " "
      }
    }

    # Text inside braces is not a paragraph of its own
    previous <- lines$previous[[line]]
    previous_in_braces <- previous > 0L && braces$depth[[lines$start[[previous]]]] > 0L

    convertible <- is_list_convertible(
      lines,
      line,
      after,
      list_indent = list_indent,
      in_intro = list_in_intro,
      has_blank_line = grepl("\n[ \t]*\n", substr(text, brace_open, brace_close)),
      top_level = top_level,
      list_moved = opens_block || opens_name_tag,
      previous_in_braces = previous_in_braces
    )

    # Two lists of the same kind that follow each other would be one list in Markdown,
    # a different marker keeps them apart.
    ordered <- (macro_widths[[i]] == nchar("\\enumerate{"))
    # roxygen2 appends `@details` to the paragraphs after the description, the tag does not keep lists apart
    between <- substr(text, text_start, list_start - 1L)
    between <- gsub("(^|\n)[ \t]?@details[ \t]*(\n|$)", "\n", between)
    follows_last_list <- is_blank(between)
    alternate <- identical(ordered, last_ordered) && !last_alternate && follows_last_list

    rendered <- NULL
    if (convertible) {
      rendered <- render_list(
        substr(text, brace_open + 1L, brace_close - 1L),
        substr(mask, brace_open + 1L, brace_close - 1L),
        ordered,
        alternate,
        list_indent,
        list_in_intro
      )
    }

    if (opens_name_tag && !is.null(rendered) && !keeps_shape_in_name_tag(rendered, after)) {
      rendered <- NULL
    }

    if (is.null(rendered)) {
      leftover <- TRUE
    } else {
      pieces[[length(pieces) + 1L]] <- substr(text, text_start, list_start - 1L)
      pieces[[length(pieces) + 1L]] <- list(lines = rendered, indent = list_indent)
      converted <- TRUE
      text_start <- brace_close + 1L
      last_ordered <- ordered
      last_alternate <- alternate
    }
  }

  pieces[[length(pieces) + 1L]] <- substr(text, text_start, nchar(text))

  list(pieces = pieces, converted = converted, leftover = leftover)
}

# Can the list that starts on `line` be converted where it is?
# This looks at the surroundings of the list only, `render_list()` looks at its items.
#
# `lines` is from `get_line_info()`, `after` is the text after the list by line,
# starting with the remainder of the last line of the list.
is_list_convertible <- function(
  lines,
  line,
  after,
  list_indent,
  in_intro,
  has_blank_line,
  top_level,
  list_moved,
  previous_in_braces
) {
  next_line <- which(!is_blank(after))[1]
  next_text <- after[next_line]
  has_next_text <- !is.na(next_text)
  next_text_on_same_line <- has_next_text && next_line == 1L
  # `after[[1]]` is the rest of the last line of the list, `after[[2]]` is the line below
  blank_line_before_next_text <- has_next_text && next_line > 2L

  # A Markdown list before the list would take it in, or be continued by it
  follows_md_list <- lines$after_md_item[[line]]
  if (follows_md_list) {
    return(FALSE)
  }

  # A Markdown block right after the list could change its meaning or be changed by it.
  # After a blank line, only another list is a problem.
  if (blank_line_before_next_text) {
    md_block_follows <- is_md_item(next_text)
  } else {
    md_block_follows <- has_next_text && is_md_block(next_text)
  }
  if (md_block_follows) {
    return(FALSE)
  }

  # A blank line in the title or the description ends it, in a list as anywhere else,
  # so none can be kept and none can be added
  if (in_intro && has_blank_line) {
    return(FALSE)
  }
  if (in_intro && top_level && needs_separator(after)) {
    return(FALSE)
  }

  if (!top_level) {
    # The remaining checks are about the indentation, which `render_item()` sets for nested lists
    return(TRUE)
  }

  # Markdown reads the list as code, or the text before it is code, which is not the place for a list
  list_is_code <- !list_moved && lines$list_too_deep[[line]]
  previous_is_code <- lines$previous_too_deep[[line]] && !previous_in_braces
  if (list_is_code || previous_is_code) {
    return(FALSE)
  }

  # Text after the list that is indented like the text of an item would become part of the last item.
  # Text on the last line of the list is safe because it is moved to the indentation of the list.
  if (has_next_text && !next_text_on_same_line && !is_tag_line(next_text)) {
    next_text_depth <- indent_width(line_indent(next_text)) - indent_width(list_indent)
    if (next_text_depth >= md_item_indent) {
      return(FALSE)
    }
  }

  TRUE
}

# Does roxygen2 keep the shape of a rendered list that is the first text of a tag with a name?
#
# For `@param` and its like, roxygen2 takes the indentation off the first line of the text,
# and off the other lines only as far as all of them share it, blank lines included.
# The list is written right after the prefix.
# It keeps its shape if another line of the tag is there too, or is blank, or if there is no other line.
#
# `rendered` are the lines of the list, `after` is the text after the list by line,
# starting with the remainder of the last line of the list.
keeps_shape_in_name_tag <- function(rendered, after) {
  rest_of_tag <- after[-1]
  next_tag <- which(is_tag_line(rest_of_tag))[1]
  if (!is.na(next_tag)) {
    rest_of_tag <- rest_of_tag[seq_len(next_tag - 1L)]
  }
  # A blank line is added before text that follows the list
  separator <- if (needs_separator(after)) ""

  other_lines <- c(rendered[-1], separator, rest_of_tag)
  # roxygen2 does not see blank lines at the end of a tag
  n_other <- max(which(!is_blank(other_lines)), 0L)
  other_lines <- other_lines[seq_len(n_other)]

  length(other_lines) == 0 || min(roxy_indent_width(other_lines)) == 0L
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
# - `in_intro`: if the line is part of the title or the description of a roxygen comment,
#   which are the first two paragraphs before the first tag.
#   A blank line added there would move the text after it to the next section.
# - `follows_name_only_tag`: if the last line with text before the line is a tag with a name and nothing else.
# - `after_md_item`: if a Markdown list is open before the line, see `in_md_list()`.
get_line_info <- function(text, mask, roxy) {
  lines <- split_lines(text)
  mask_lines <- split_lines(mask)
  n <- length(lines)
  end <- cumsum(nchar(lines) + 1L) - 1L
  start <- end - nchar(lines) + 1L

  filled <- !is_blank(lines)
  indent <- line_indent(lines)

  # The running maximum of the indexes of the lines with text, shifted by one line
  previous <- c(0L, cummax(ifelse(filled, seq_len(n), 0L)))[seq_len(n)]
  # Looked up by `previous`, with a first element for "none"
  previous_indent <- c("", indent)[previous + 1L]
  deeper_than_previous <- previous > 0L & indent_width(indent) - indent_width(previous_indent) >= md_code_indent
  list_indent <- ifelse(deeper_than_previous, previous_indent, indent)

  # Markdown also reads text as code that is indented by four or more columns overall.
  # The least indented line shows where the text starts.
  base <- min(indent_width(indent[filled]), Inf)
  if (roxy) {
    # roxygen2 takes one space off after the prefix, more than that is indentation
    base <- min(base, 1L)
  }

  is_tag <- is_tag_line(mask_lines)
  section <- cumsum(is_tag)
  n_paragraphs <- cumsum(diff(c(FALSE, filled)) == 1L)

  list(
    text = lines,
    start = start,
    end = end,
    list_indent = list_indent,
    list_too_deep = indent_width(list_indent) - base >= md_code_indent,
    previous = previous,
    previous_too_deep = previous > 0L & indent_width(previous_indent) - base >= md_code_indent,
    # The title and the description are the first two paragraphs
    in_intro = section == 0L & n_paragraphs <= 2L,
    # Looked up by `previous`, with a first element for "none"
    follows_name_only_tag = c(FALSE, is_name_only_tag(lines))[previous + 1L],
    after_md_item = in_md_list(mask_lines, is_tag)
  )
}

# For each line: is a Markdown list open before it?
#
# A list is opened by a line that starts with a list marker.
# It is closed by the next tag other than `@details`,
# and by text after a blank line that is not indented like the text of the item.
in_md_list <- function(lines, is_tag) {
  is_item <- is_md_item(lines)
  filled <- !is_blank(lines)
  indent <- indent_width(line_indent(lines))

  out <- logical(length(lines))
  # roxygen2 appends `@details` to the paragraphs after the description, the tag does not close a list
  closes_list <- is_tag & !grepl("^[ \t]?@details([ \t]|$)", lines)
  open <- FALSE
  item_indent <- 0L
  after_blank <- FALSE

  for (i in seq_along(lines)) {
    out[[i]] <- open && !closes_list[[i]]
    if (closes_list[[i]]) {
      open <- FALSE
    }
    if (is_item[[i]]) {
      open <- TRUE
      item_indent <- indent[[i]]
    } else if (filled[[i]] && !is_tag[[i]] && after_blank && indent[[i]] - item_indent < md_item_indent) {
      open <- FALSE
    }
    after_blank <- !filled[[i]]
  }

  out
}

# Text that follows a list must be separated by a blank line,
# it would be part of the last item otherwise.
# `lines` is the text after the list, starting with the remainder of the last line of the list.
needs_separator <- function(lines) {
  if (!is_blank(lines[[1]])) {
    return(TRUE)
  }
  length(lines) > 1 && !is_blank(lines[[2]]) && !is_tag_line(lines[[2]])
}

# Renders the body of a list as Markdown lines, returns `NULL` if the body is not understood
render_list <- function(body, mask, ordered, alternate, indent, in_intro) {
  # A roxygen tag inside a list means that the braces match by accident
  if (any(is_tag_line(split_lines(mask)))) {
    return(NULL)
  }

  braces <- scan_braces(mask)

  if (has_verbatim_lines(mask, braces)) {
    return(NULL)
  }

  item_starts <- as.integer(gregexpr("\\\\item(?![A-Za-z])", mask, perl = TRUE)[[1]])
  item_starts <- item_starts[item_starts > 0L]
  item_starts <- item_starts[!braces$escaped[item_starts] & braces$depth[item_starts] == 0L]

  if (length(item_starts) == 0) {
    return(NULL)
  }
  text_before_first_item <- substr(mask, 1L, item_starts[[1]] - 1L)
  if (!is_blank(text_before_first_item)) {
    return(NULL)
  }

  # From after `\item` to before the next `\item`
  from <- item_starts + nchar("\\item")
  to <- c(item_starts[-1] - 1L, nchar(mask))
  out <- vector("list", length(item_starts))

  for (i in seq_along(item_starts)) {
    pos <- find_item_text(substr(mask, from[[i]], to[[i]]))
    if (is.null(pos)) {
      return(NULL)
    }
    pos <- pos + from[[i]] - 1L
    cut_item <- function(x) {
      paste0(substr(x, pos[["text_start"]], pos[["text_end"]]), substr(x, pos[["space_start"]], pos[["space_end"]]))
    }

    if (ordered) {
      marker <- paste0(i, if (alternate) ") " else ". ")
    } else {
      marker <- if (alternate) "- " else "* "
    }

    lines <- render_item(
      cut_item(body),
      cut_item(mask),
      marker,
      indent,
      last = (i == length(item_starts)),
      in_intro = in_intro
    )
    if (is.null(lines)) {
      return(NULL)
    }
    out[[i]] <- lines
  }

  unlist(out)
}

# Is there text over several lines whose whitespace matters?
# Changing the indentation of an item would change such text.
has_verbatim_lines <- function(mask, braces) {
  verbatim_rx <- "\\\\(preformatted|verb|code|samp|kbd|eqn|deqn|out|dontrun|donttest|dontshow|testonly)\\{"
  found <- gregexpr(verbatim_rx, mask)[[1]]
  macro_starts <- as.integer(found)
  macro_widths <- attr(found, "match.length")

  for (i in which(macro_starts > 0L)) {
    brace_open <- macro_starts[[i]] + macro_widths[[i]] - 1L
    brace_close <- braces$partner[[brace_open]]
    if (is.na(brace_close) || braces$escaped[[macro_starts[[i]]]]) {
      next
    }
    if (grepl("\n", substr(mask, brace_open, brace_close), fixed = TRUE)) {
      return(TRUE)
    }
  }

  FALSE
}

# Finds the text of an item in what follows `\item`,
# both for `\item text` and for `\item{text}`.
# Returns the first and the last position of the text,
# and of the whitespace after the closing brace for `\item{text}`.
# Returns `NULL` for everything else, in particular for `\item{term}{definition}` and `\item[label]`.
find_item_text <- function(text) {
  if (startsWith(text, "[") || is_blank(text)) {
    return(NULL)
  }

  n <- nchar(text)
  brace_open <- attr(regexpr("^[ \t\n]*", text), "match.length") + 1L
  if (substr(text, brace_open, brace_open) != "{") {
    return(c(text_start = 1L, text_end = n, space_start = n + 1L, space_end = n))
  }

  brace_close <- scan_braces(text)$partner[[brace_open]]
  if (is.na(brace_close) || !is_blank(substr(text, brace_close + 1L, n))) {
    return(NULL)
  }

  inner <- sub("[ \t\n]+$", "", substr(text, brace_open + 1L, brace_close - 1L))
  if (inner == "") {
    return(NULL)
  }

  c(
    text_start = brace_open + 1L,
    text_end = brace_open + nchar(inner),
    space_start = brace_close + 1L,
    space_end = n
  )
}

# Renders an item as Markdown lines, returns `NULL` if Markdown would read its text differently
render_item <- function(content, mask, marker, indent, last, in_intro) {
  # What follows the last line break belongs to the line of the next item or of the closing brace.
  # Blank lines between items are kept.
  trailing_rx <- if (last) "[ \t\n]+$" else "\n[ \t]*$"
  content <- sub(trailing_rx, "", content)
  mask <- sub(trailing_rx, "", mask)

  child_indent <- paste0(indent, strrep(" ", nchar(marker)))

  parts <- split_at_lists(content, mask, top_level = FALSE, indent = child_indent, in_intro = in_intro)
  if (parts$leftover) {
    return(NULL)
  }

  lines <- assemble_lines(parts$pieces)
  if (in_intro && lines$separated) {
    return(NULL)
  }
  text <- lines$text
  fixed <- lines$fixed

  first <- which(fixed | !is_blank(text))[[1]]
  starts_with_list <- fixed[[first]]
  if (starts_with_list) {
    return(NULL)
  }
  text <- text[first:length(text)]
  fixed <- fixed[first:length(fixed)]

  # Continuation lines are aligned with the text of the first line,
  # the indentation relative to each other is kept.
  is_continuation <- !fixed
  is_continuation[[1]] <- FALSE
  continuation <- sub("[ \t]+$", "", text[is_continuation])
  common <- common_indent(continuation)
  continuation <- substr(continuation, nchar(common) + 1L, nchar(continuation))
  continuation_depth <- indent_width(line_indent(continuation))
  first_text <- trimws(text[[1]], whitespace = "[ \t]")

  # Text after a nested list that is indented like the text of its items would become part of its last item.
  # Such text is on a line that is not from a list, and the line with text before it is.
  filled <- which(!is_blank(text))
  previous_filled <- filled[-length(filled)]
  next_filled <- filled[-1]
  first_after_list <- next_filled[fixed[previous_filled] & !fixed[next_filled]]
  # `continuation_depth` has one element per continuation line, `first_after_list` are indexes into all lines
  joins_nested_list <- continuation_depth[match(first_after_list, which(is_continuation))] >= md_item_indent
  if (any(joins_nested_list)) {
    return(NULL)
  }

  # Text that would start a new block in Markdown cannot be copied
  starts_block <- is_md_block(c(first_text, continuation))
  follows_blank_line <- c(FALSE, is_blank(text[-length(text)]))[is_continuation]
  is_code <- follows_blank_line & continuation_depth >= md_code_indent
  if (any(starts_block) || any(is_code)) {
    return(NULL)
  }

  continuation <- paste0(child_indent, continuation)
  continuation[is_blank(continuation)] <- ""

  text[[1]] <- paste0(indent, marker, first_text)
  text[is_continuation] <- continuation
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
  # The indentation of the list before the current piece, `NULL` if the piece before is not a list
  list_indent <- NULL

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
      list_indent <- piece$indent
    } else {
      new_text <- split_lines(piece)
      new_fixed <- rep(FALSE, length(new_text))

      if (!is.null(list_indent)) {
        separate <- needs_separator(new_text)
        separated <- separated || separate

        # The remainder of the last line of the list
        if (is_blank(new_text[[1]])) {
          new_text <- new_text[-1]
          new_fixed <- new_fixed[-1]
        } else {
          new_text[[1]] <- paste0(list_indent, sub("^[ \t]+", "", new_text[[1]]))
          new_fixed[[1]] <- TRUE
        }

        if (separate) {
          new_text <- c("", new_text)
          new_fixed <- c(TRUE, new_fixed)
        }
      }

      text <- c(text, new_text)
      fixed <- c(fixed, new_fixed)
      list_indent <- NULL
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
