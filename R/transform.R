transform_files <- function(files, scope) {
  force(scope)

  transformer <- function(text) {
    transform_roxy_lines(text, scope)
  }

  if (scope == "parens") {
    transformer <- parens_transformer(files)
  }

  changed <- transform_lines(files, transformer)

  if (is_roxygen_field_markdown()) {
    ui_info("Running {ui_code('devtools::document()')}")
    devtools::document(proj_get())
  } else {
    ui_todo("Run {ui_code('devtools::document()')}")
  }

  ui_todo("Review the changes carefully")
  ui_todo("Commit the changes to version control")
  if (!(scope %in% c("full", "parens"))) {
    ui_todo("Run {ui_code('roxygen2md::roxygen2md()')} with a stricter {ui_code('scope')} argument")
  }

  invisible(changed)
}

transform_roxy_lines <- function(text, scope) {
  roxy_lines <- get_roxy_lines(text)
  collapsed_text <- paste(text[roxy_lines], collapse = "\n")

  if (scope == "full" && has_rd_list(collapsed_text)) {
    # Converting a list changes the number of lines
    return(transform_roxy_blocks(text, roxy_lines, scope))
  }

  new_text <- text
  new_text[roxy_lines] <- strsplit(markdownify(collapsed_text, scope), "\n")[[1]]

  new_text
}

# Like `transform_roxy_lines()`, but converts each block of roxygen comments with a list on its own,
# because converting a list changes the number of lines.
# The other blocks are converted together, as in `transform_roxy_lines()`.
transform_roxy_blocks <- function(text, roxy_lines, scope) {
  runs <- rle(as.vector(roxy_lines))
  block <- rep(seq_along(runs$lengths), runs$lengths)
  block_text <- vapply(split(text, block), paste, character(1), collapse = "\n", USE.NAMES = FALSE)
  has_list <- runs$values & has_rd_list(block_text)

  other_lines <- roxy_lines & !has_list[block]
  new_text <- text
  if (any(other_lines)) {
    collapsed_text <- paste(text[other_lines], collapse = "\n")
    new_text[other_lines] <- strsplit(markdownify(collapsed_text, scope), "\n")[[1]]
  }

  blocks <- unname(split(new_text, block))
  blocks[has_list] <- map(block_text[has_list], function(x) split_lines(markdownify(x, scope)))

  unlist(blocks)
}

get_roxy_lines <- function(text) {
  re_matches(
    text,
    rex(
      start,
      any_blanks,
      one_or_more("#"),
      "'"
    )
  )
}
