test_that("parens scope appends parentheses to known functions", {
  functions <- c("fun", ".hidden", "print.cls", "pkg::fun")

  expect_equal(
    markdownify("Use `fun` here.", "parens", functions = functions),
    "Use `fun()` here."
  )
  expect_equal(
    markdownify("`fun`, `.hidden`, `print.cls` and `pkg::fun`", "parens", functions = functions),
    "`fun()`, `.hidden()`, `print.cls()` and `pkg::fun()`"
  )
  expect_equal(
    markdownify(c("`fun`", "text", "`fun`"), "parens", functions = functions),
    c("`fun()`", "text", "`fun()`")
  )
  expect_equal(
    markdownify("#' Title with `fun`\n#'\n#' @param x Passed to `fun`,\n#'   or to `fun`.\n#' @return See `fun`.", "parens", functions = functions),
    "#' Title with `fun()`\n#'\n#' @param x Passed to `fun()`,\n#'   or to `fun()`.\n#' @return See `fun()`."
  )
  expect_equal(
    markdownify("#' @seealso `fun`\n#' @section About `fun`:\n#' See [the `fun` function][fun].", "parens", functions = functions),
    "#' @seealso `fun()`\n#' @section About `fun()`:\n#' See [the `fun()` function][fun]."
  )
})

test_that("parens scope leaves unknown and non-name code spans alone", {
  functions <- c("fun", "pkg::fun", "%||%", "fun<-", "a b")

  expect_unchanged <- function(text) {
    expect_equal(markdownify(text, "parens", functions = functions), text)
  }

  # Unknown names, including other packages and case variants
  expect_unchanged("`other`, `Fun`, `fun2`, `other::fun`, `pkg::other` and `pkg:::fun`")
  # Already parenthesized, calls and other code
  expect_unchanged("`fun()`, `fun(x)`, `fun ()`, `fun `, ` fun`, `fun + 1`, `fun$x`, `?fun`")
  # Operators and replacement functions are not names
  expect_unchanged("`%||%`, `fun<-` and `a b`")
  # Not a code span
  expect_unchanged("fun, 'fun', \"fun\", \\code{fun}, \\link{fun}, \\code{\\link{fun}}, [fun], [fun()]")
  expect_unchanged("")
})

test_that("parens scope leaves links, delimiters and escapes alone", {
  functions <- "fun"

  expect_unchanged <- function(text) {
    expect_equal(markdownify(text, "parens", functions = functions), text)
  }

  expect_unchanged("[`fun`], [`fun`][topic] and [`fun`](https://example.com)")
  expect_unchanged("`fun`() and `fun`(x)")
  expect_unchanged("``fun`` and ```fun```")
  # The middle `fun` is not a code span
  expect_unchanged("`a`fun`b`")
  expect_unchanged("`` `fun` ``")
  # An unmatched backtick does not open a code span
  expect_unchanged("`fun")
  expect_unchanged("Escaped \\` and `fun`")
  expect_unchanged("\\code{x} and `fun`")
  expect_unchanged("\\link[pkg]{x} and `fun`")
  # A code span that spans lines
  expect_unchanged("#' `fun\n#' fun`")

  # Backslashes that are not macros with arguments are harmless
  expect_equal(
    markdownify("Passed via \\dots to `fun`, 5\\% of the time", "parens", functions = functions),
    "Passed via \\dots to `fun()`, 5\\% of the time"
  )
  # Only the affected paragraph is skipped
  expect_equal(
    markdownify("#' \\code{x} and `fun`\n#'\n#' `fun`", "parens", functions = functions),
    "#' \\code{x} and `fun`\n#'\n#' `fun()`"
  )
})

test_that("parens scope leaves code blocks alone", {
  functions <- "fun"

  expect_equal(
    markdownify("#' `fun`\n#' ```r\n#' `fun`\n#' ```\n#' `fun`", "parens", functions = functions),
    "#' `fun()`\n#' ```r\n#' `fun`\n#' ```\n#' `fun()`"
  )
  expect_equal(
    markdownify("#' ~~~\n#' `fun`\n#' ```\n#' `fun`\n#' ~~~\n#' `fun`", "parens", functions = functions),
    "#' ~~~\n#' `fun`\n#' ```\n#' `fun`\n#' ~~~\n#' `fun()`"
  )
  # An unclosed fence extends to the next tag
  expect_equal(
    markdownify("#' ```\n#' `fun`\n#'\n#' `fun`\n#' @return `fun`", "parens", functions = functions),
    "#' ```\n#' `fun`\n#'\n#' `fun`\n#' @return `fun()`"
  )
  # Indented code block
  expect_equal(
    markdownify("#' `fun`\n#'\n#'     `fun`\n#'     `fun`\n#'\n#' `fun`", "parens", functions = functions),
    "#' `fun()`\n#'\n#'     `fun`\n#'     `fun`\n#'\n#' `fun()`"
  )
  # Indented continuation lines are not code blocks
  expect_equal(
    markdownify("#' @param x Text\n#'     `fun`", "parens", functions = functions),
    "#' @param x Text\n#'     `fun()`"
  )
})

test_that("parens scope leaves tags without prose alone", {
  functions <- "fun"

  text <- paste(
    "#' @examples",
    "#' `fun` <- 1",
    "#'",
    "#' `fun`",
    "#' @examplesIf interactive()",
    "#' `fun`",
    "#' @usage `fun`",
    "#' @name `fun`",
    "#' @rdname `fun`",
    "#' @aliases `fun`",
    "#' @family `fun`",
    "#' @keywords `fun`",
    "#' @inheritParams `fun`",
    "#' @eval `fun`",
    "#' @rawRd `fun`",
    "#' @references `fun`",
    "#' @unknown `fun`",
    sep = "\n"
  )
  expect_equal(markdownify(text, "parens", functions = functions), text)

  expect_equal(
    markdownify(paste0(text, "\n#' @details `fun`"), "parens", functions = functions),
    paste0(text, "\n#' @details `fun()`")
  )

  text <- "#' `fun`\n#' @noMd\n#' @details `fun`"
  expect_equal(markdownify(text, "parens", functions = functions), text)
})

test_that("parens scope leaves documented arguments alone", {
  functions <- c("fun", "other", "third")

  expect_equal(
    markdownify("#' `fun` and `other`\n#' @param fun A function, see `fun` and `other`", "parens", functions = functions),
    "#' `fun` and `other()`\n#' @param fun A function, see `fun` and `other()`"
  )
  expect_equal(
    markdownify("#' @param fun,other Like `fun`, `other` and `third`", "parens", functions = functions),
    "#' @param fun,other Like `fun`, `other` and `third()`"
  )
  # Each element is treated separately
  expect_equal(
    markdownify(c("#' @param fun `fun`", "#' `fun`"), "parens", functions = functions),
    c("#' @param fun `fun`", "#' `fun()`")
  )
})

test_that("parens scope is idempotent", {
  functions <- c("fun", "pkg::fun")
  text <- c(
    "#' `fun` and `pkg::fun`, [`fun`], `fun`() and ``fun``\n#'\n#' @param fun `fun`\n#' @return `pkg::fun`",
    "`fun`"
  )

  once <- markdownify(text, "parens", functions = functions)
  expect_false(identical(once, text))
  expect_equal(markdownify(once, "parens", functions = functions), once)
})

test_that("parens scope preserves line structure", {
  functions <- "fun"

  expect_equal(markdownify("`fun`\n", "parens", functions = functions), "`fun()`\n")
  expect_equal(markdownify("\n\n`fun`\n\n", "parens", functions = functions), "\n\n`fun()`\n\n")
  expect_equal(markdownify("  #' `fun`\r\n  ##' `fun`", "parens", functions = functions), "  #' `fun()`\r\n  ##' `fun()`")
  expect_equal(markdownify("ä `fun` ä `fun`", "parens", functions = functions), "ä `fun()` ä `fun()`")
})

test_that("parens scope requires valid functions", {
  expect_error(markdownify("`fun`", "parens"), "functions")
  expect_error(markdownify("`fun`", "parens", functions = 1), "character")
  expect_error(markdownify("`fun`", "parens", functions = c("fun", NA)), "missing")
  expect_equal(markdownify("`fun`", "parens", functions = character()), "`fun`")
})

test_that("other scopes ignore functions", {
  expect_equal(markdownify("\\code{fun} `fun`", "simple", functions = "fun"), "`fun` `fun`")
  expect_equal(markdownify("`fun`", "none", functions = "fun"), "`fun`")
})

test_that("find_definitions() describes top-level expressions", {
  defs <- find_definitions(c(
    "f <- function(x, ...) {",
    "  g <- function(y) y",
    "}",
    "h = function() NULL",
    "\"i\" <- \\(z) z",
    "j <- 1",
    "k <- if (TRUE) function() 1 else function() 2",
    "NULL",
    "l$m <- function() NULL"
  ))

  expect_equal(defs$name, c("f", "h", "i", "j", "k", NA, NA))
  expect_equal(defs$is_function, c(TRUE, TRUE, TRUE, FALSE, FALSE, NA, NA))
  expect_equal(defs$formals[1:3], list(c("x", "..."), character(), "z"))
  expect_equal(defs$start, c(1, 4, 5, 6, 7, 8, 9))
  expect_equal(defs$end, c(3, 4, 5, 6, 7, 8, 9))

  expect_error(find_definitions("f <- function("), "parse")
  expect_error(find_definitions("f <- function(", "R/broken.R"), "broken")
})

test_that("find_package_functions() only returns unambiguous functions", {
  dir <- tempfile("parens")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  a <- file.path(dir, "a.R")
  b <- file.path(dir, "b.R")
  writeLines(c("f <- function() NULL", "g <- function() NULL", "obj <- 1", "`%op%` <- function(x, y) x"), a)
  writeLines(c("g <- NULL", "h <- function() NULL", "made <- factory()"), b)

  expect_equal(find_package_functions(c(a, b)), c("f", "%op%", "h"))
  expect_equal(find_package_functions(character()), character())
})

test_that("parens_transformer() works per block and excludes arguments", {
  dir <- tempfile("parens")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  path <- file.path(dir, "a.R")
  text <- c(
    "#' Title with `one`, `two`, `pkg::one`, `obj` and `x`",
    "#'",
    "#' @param two A function like `two`, not `one`",
    "#' @param ... Passed on to `three`",
    "one <- function(two, three, ...) {",
    "  # `one`",
    "  \"`one`\"",
    "}",
    "",
    "#' `one`, `two` and `three`",
    "#' @param x `x`",
    "two <- function(x, one) {",
    "  #' @description",
    "  #' Inner block: `one`, `two`, `three` and `x`",
    "  x",
    "}",
    "",
    "#' `one` and `x`",
    "#' @name topic",
    "NULL",
    "",
    "three <- function(x) x",
    "obj <- 1",
    "x <- function() NULL",
    "x <- 2",
    "",
    "#' Trailing block: `one`",
    "#' @examples",
    "#' `one`"
  )
  writeLines(text, path)

  transformer <- parens_transformer(path, package = "pkg")
  new_text <- transformer(text)

  expect_equal(
    new_text[c(1, 3, 4, 6, 7, 10, 11, 14, 18, 27, 29)],
    c(
      "#' Title with `one()`, `two`, `pkg::one()`, `obj` and `x`",
      "#' @param two A function like `two`, not `one()`",
      "#' @param ... Passed on to `three`",
      "  # `one`",
      "  \"`one`\"",
      "#' `one`, `two()` and `three()`",
      "#' @param x `x`",
      "  #' Inner block: `one`, `two()`, `three()` and `x`",
      "#' `one()` and `x`",
      "#' Trailing block: `one()`",
      "#' `one`"
    )
  )
  expect_equal(new_text[-c(1, 3, 10, 14, 18, 27)], text[-c(1, 3, 10, 14, 18, 27)])
  expect_equal(transformer(new_text), new_text)
  expect_equal(transformer(character()), character())
  expect_equal(transformer("x <- 1"), "x <- 1")
})

test_that("roxygen2md() supports the parens scope", {
  dir <- tempfile("parens")
  dir.create(file.path(dir, "R"), recursive = TRUE)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  writeLines(
    c("Package: pkg", "Version: 0.0.1", "Encoding: UTF-8", "Roxygen: list(markdown = FALSE)"),
    file.path(dir, "DESCRIPTION")
  )
  path <- file.path(dir, "R", "a.R")
  text <- c(
    "#' Like `two` and `pkg::two`, but for `x`",
    "#' @param two Not `two`",
    "one <- function(two) NULL",
    "",
    "#' Like `one`, see [`one`]",
    "two <- function() NULL"
  )
  writeLines(text, path)

  run <- function() {
    suppressMessages(usethis::with_project(dir, roxygen2md_local("parens"), quiet = TRUE))
  }

  expect_equal(unname(run()), TRUE)
  expect_equal(
    readLines(path),
    c(
      "#' Like `two` and `pkg::two()`, but for `x`",
      "#' @param two Not `two`",
      "one <- function(two) NULL",
      "",
      "#' Like `one()`, see [`one`]",
      "two <- function() NULL"
    )
  )
  expect_equal(unname(run()), FALSE)

  writeLines("one <- function(", path)
  expect_error(run(), "a.R")
})
