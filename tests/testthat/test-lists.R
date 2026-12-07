test_that("convert_lists() converts the list from the feature request", {
  input <- "Here are the items:\n  \\itemize{\n   \\item{item-1}\n   \\item{item-2}\n  }"
  output <- "Here are the items:\n  * item-1\n  * item-2"

  expect_equal(convert_lists(input), output)
  expect_equal(markdownify(input), output)
})

test_that("convert_lists() understands both forms of items", {
  expect_equal(
    convert_lists("\\itemize{\n\\item a\n\\item{b}\n\\item {c}\n\\item\n  d\n}"),
    "* a\n* b\n* c\n* d"
  )
})

test_that("convert_lists() converts lists on a single line", {
  expect_equal(convert_lists("\\itemize{\\item a \\item b}"), "* a\n* b")
  expect_equal(convert_lists("\\itemize{\\item{a}\\item{b}}"), "* a\n* b")
  expect_equal(convert_lists("See \\itemize{\\item a} for\nmore"), "See\n* a\n\nfor\nmore")
})

test_that("convert_lists() numbers the items of ordered lists", {
  expect_equal(
    convert_lists("\\enumerate{\n  \\item a\n  \\item{b}\n  \\item c\n}"),
    "1. a\n2. b\n3. c"
  )
  expect_equal(
    convert_lists(paste0("\\enumerate{", strrep("\\item a\n  b\n", 10), "}")),
    paste(c(sprintf("%d. a\n   b", 1:9), "10. a\n    b"), collapse = "\n")
  )
})

test_that("convert_lists() converts nested lists", {
  expect_equal(
    convert_lists(paste(
      "\\itemize{",
      "  \\item a",
      "  \\itemize{",
      "    \\item b",
      "    \\enumerate{",
      "      \\item{c}",
      "      \\item{d}",
      "    }",
      "  }",
      "  \\item{e",
      "    \\enumerate{\\item f \\item g}",
      "  }",
      "}",
      sep = "\n"
    )),
    paste(
      "* a",
      "  * b",
      "    1. c",
      "    2. d",
      "* e",
      "  1. f",
      "  2. g",
      sep = "\n"
    )
  )
})

test_that("convert_lists() separates text that follows a list", {
  expect_equal(convert_lists("\\itemize{\n\\item a\n}\nText"), "* a\n\nText")
  expect_equal(convert_lists("\\itemize{\n\\item a\n} Text"), "* a\n\nText")
  expect_equal(convert_lists("\\itemize{\n\\item a\n}\n\nText"), "* a\n\nText")
  expect_equal(convert_lists("\\itemize{\n\\item a\n}\n"), "* a\n")
  expect_equal(convert_lists("\\itemize{\n\\item a\n}\n@return b"), "* a\n@return b")
  expect_equal(
    convert_lists("\\itemize{\n\\item a\n  \\itemize{\n  \\item b\n  }\n  c\n\\item d\n}"),
    "* a\n  * b\n\n  c\n* d"
  )
})

test_that("convert_lists() indents the continuation lines of items", {
  expect_equal(
    convert_lists("\\itemize{\n  \\item a\n      b\n        c\n\n      d\n  \\item{e\nf}\n}"),
    "* a\n  b\n    c\n\n  d\n* e\n  f"
  )
  expect_equal(
    convert_lists("\\enumerate{\n\\item a\nb\n\n\\item c\n}"),
    "1. a\n   b\n\n2. c"
  )
})

test_that("convert_lists() keeps the indentation of the list", {
  expect_equal(convert_lists("  \\itemize{\n    \\item a\n  b\n  }"), "  * a\n    b")
  expect_equal(convert_lists("\t\\itemize{\n\\item a\n}"), "\t* a")

  # Four or more columns relative to the text before the list would not be a list in Markdown
  expect_equal(convert_lists("Text\n   \\itemize{\\item a}"), "Text\n   * a")
  expect_equal(convert_lists("Text\n    \\itemize{\\item a}"), "Text\n* a")
  expect_equal(convert_lists("  Text\n\n        \\itemize{\\item a}"), "  Text\n\n  * a")
})

test_that("convert_lists() runs after the conversion of inline markup", {
  input <- paste(
    "\\itemize{",
    "  \\item \\strong{a}: \\code{b}",
    "  \\item{\\emph{c} and \\code{\\link{d}}}",
    "  \\item \\href{https://example.com}{e}",
    "}",
    sep = "\n"
  )

  expect_equal(
    markdownify(input),
    "* **a**: `b`\n* *c* and [d()]\n* [e](https://example.com)"
  )
  expect_equal(
    convert_lists(input),
    paste(
      "* \\strong{a}: \\code{b}",
      "* \\emph{c} and \\code{\\link{d}}",
      "* \\href{https://example.com}{e}",
      sep = "\n"
    )
  )
})

test_that("convert_lists() keeps the prefix of roxygen comments", {
  input <- paste(
    "#' Title",
    "#'",
    "#' Description:",
    "#' \\itemize{",
    "#'   \\item a",
    "#'     b",
    "#'   \\item{c}",
    "#' }",
    "#'",
    "#' @param x One of:",
    "#'   \\enumerate{",
    "#'     \\item{d}",
    "#'     \\item{e}",
    "#'   }",
    "#'   and more.",
    "#' @return f",
    sep = "\n"
  )
  output <- paste(
    "#' Title",
    "#'",
    "#' Description:",
    "#' * a",
    "#'   b",
    "#' * c",
    "#'",
    "#' @param x One of:",
    "#'   1. d",
    "#'   2. e",
    "#'",
    "#'   and more.",
    "#' @return f",
    sep = "\n"
  )

  expect_equal(convert_lists(input), output)
  expect_equal(markdownify(input), output)
  expect_equal(convert_lists(gsub("#'", "  ##'", input)), gsub("#'", "  ##'", output))
})

test_that("convert_lists() adds no blank line to the title or the description", {
  # The text after the blank line would become the details
  input <- "#' Title\n#'\n#' Description:\n#' \\itemize{\n#'   \\item a\n#' }\n#' More description."
  expect_equal(convert_lists(input), input)

  nested <- "#' Title\n#'\n#' \\itemize{\n#' \\item a\n#' \\itemize{\\item b}\n#' c\n#' }"
  expect_equal(convert_lists(nested), nested)

  expect_equal(
    convert_lists("#' Title\n#'\n#' Description.\n#'\n#' \\itemize{\n#'   \\item a\n#' }\n#' More details."),
    "#' Title\n#'\n#' Description.\n#'\n#' * a\n#'\n#' More details."
  )
  expect_equal(
    convert_lists("#' @description\n#' \\itemize{\n#'   \\item a\n#' }\n#' More description."),
    "#' @description\n#' * a\n#'\n#' More description."
  )
})

test_that("convert_lists() does not convert lists that span different prefixes", {
  input <- "#' \\itemize{\n#' \\item a\n  #' \\item b\n  #' }"
  expect_equal(convert_lists(input), input)

  expect_equal(
    convert_lists("#' \\itemize{\\item a}\n  #' \\itemize{\\item b}\n\\itemize{\\item c}"),
    "#' * a\n  #' * b\n* c"
  )
})

test_that("convert_lists() leaves definition lists alone", {
  input <- "\\describe{\n  \\item{a}{b}\n  \\item{c}{\\itemize{\\item d}}\n}"
  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)

  two_args <- c(
    "\\itemize{\n  \\item{a}{b}\n}",
    "\\itemize{\n  \\item{a} {b}\n}",
    "\\itemize{\n  \\item a\n  \\item{b}{c}\n}",
    "\\itemize{\n  \\item a\n  \\describe{\\item{b}{c}}\n  \\item{d}{e}\n}"
  )
  expect_equal(convert_lists(two_args), two_args)

  # Inside an item, a definition list is part of the text
  expect_equal(
    convert_lists("\\itemize{\n  \\item a\n    \\describe{\\item{b}{c}}\n}"),
    "* a\n  \\describe{\\item{b}{c}}"
  )
})

test_that("convert_lists() leaves unusual input unchanged", {
  input <- c(
    # Unbalanced
    "\\itemize{\n  \\item a",
    "\\itemize{\n  \\item{a\n}",
    "\\itemize{\n  \\item a \\}",
    # No items, or text before the first item
    "\\itemize{}",
    "\\itemize{a}",
    "\\itemize{\n  a\n  \\item b\n}",
    # Empty items, items with a label or with text after the braces
    "\\itemize{\n  \\item\n  \\item b\n}",
    "\\itemize{\n  \\item{}\n}",
    "\\itemize{\n  \\item[a] b\n}",
    "\\itemize{\n  \\item{a} b\n}",
    # An item that starts with a list
    "\\itemize{\n  \\item \\itemize{\\item a}\n}",
    # A list in an item that cannot be converted, or that is nested in other markup
    "\\itemize{\n  \\item a\n  \\itemize{\\item{b}{c}}\n}",
    "\\itemize{\n  \\item a \\emph{\\itemize{\\item b}}\n}",
    # A list inside other markup
    "\\emph{\\itemize{\\item a}}",
    # A roxygen tag inside the list
    "#' \\itemize{\n#'   \\item a\n#' @param x b\n#' }",
    # Not a list
    "\\\\itemize{\\item a}",
    "\\itemized{\\item a}",
    "\\itemize {\\item a}"
  )

  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)
})

test_that("convert_lists() converts the lists it understands next to those it does not", {
  expect_equal(
    convert_lists("\\itemize{\\item{a}{b}}\n\\itemize{\\item c}\n\\enumerate{\\item d"),
    "\\itemize{\\item{a}{b}}\n* c\n\n\\enumerate{\\item d"
  )
  expect_equal(convert_lists("} \\itemize{\\item \\{ a}"), "}\n* \\{ a")
})

test_that("convert_lists() is vectorized and keeps text without lists", {
  input <- c("a", "", NA, "\\item b", " c\n\n d \n", "#' \\code{e}\n#'   f  ")
  expect_identical(convert_lists(input), input)
  expect_identical(convert_lists(character()), character())
  expect_equal(convert_lists(c("\\itemize{\\item a}", "b")), c("* a", "b"))
})

test_that("only the full scope converts lists", {
  input <- "\\itemize{\n  \\item \\code{a}\n}"

  expect_equal(markdownify(input, "full"), "* `a`")
  expect_equal(markdownify(input, "simple"), "\\itemize{\n  \\item `a`\n}")
  expect_equal(markdownify(input, "unlink"), input)
  expect_equal(markdownify(input, "indent"), input)
  expect_equal(markdownify(input, "none"), input)
})

test_that("transform_roxy_lines() converts lists block by block", {
  input <- c(
    "#' Title",
    "#'",
    "#' @param x One of:",
    "#'   \\itemize{",
    "#'     \\item \\code{a}",
    "#'     \\item{b}",
    "#'   }",
    "f <- function(x) {",
    "  #' \\itemize{",
    "  x",
    "}",
    "",
    "#' \\emph{Title}",
    "#' }",
    "g <- function() {}"
  )

  expect_equal(
    transform_roxy_lines(input, "full"),
    c(
      "#' Title",
      "#'",
      "#' @param x One of:",
      "#'   * `a`",
      "#'   * b",
      "f <- function(x) {",
      "  #' \\itemize{",
      "  x",
      "}",
      "",
      "#' *Title*",
      "#' }",
      "g <- function() {}"
    )
  )

  simple <- input
  simple[[5]] <- "#'     \\item `a`"
  simple[[13]] <- "#' *Title*"
  expect_equal(transform_roxy_lines(input, "simple"), simple)
  expect_equal(transform_roxy_lines(input, "none"), input)
})

test_that("transform_roxy_lines() keeps files without lists", {
  input <- c(
    "#' \\emph{Title}",
    "#'",
    "#' @param x \\code{\\link{a}}",
    "f <- function(x) {}",
    "",
    "  #' Text",
    "g <- function() {}"
  )

  expect_equal(
    transform_roxy_lines(input, "full"),
    c(
      "#' *Title*",
      "#'",
      "#' @param x [a()]",
      "f <- function(x) {}",
      "",
      "  #' Text",
      "g <- function() {}"
    )
  )
  expect_equal(transform_roxy_lines(input, "none"), input)
  expect_equal(transform_roxy_lines(c("f <- 1", ""), "full"), c("f <- 1", ""))
})
