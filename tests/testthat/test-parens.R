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

  transformer <- parens_transformer(path, package = "pkg", namespace = tempfile())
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

  # A broken file aborts before anything is changed, and the error names the caller
  writeLines("one <- function(", path)
  writeLines(
    c("Package: pkg", "Version: 0.0.1", "Encoding: UTF-8"),
    file.path(dir, "DESCRIPTION")
  )
  expect_error(run(), "a.R")
  expect_equal(readLines(file.path(dir, "DESCRIPTION")), c("Package: pkg", "Version: 0.0.1", "Encoding: UTF-8"))
  cnd <- tryCatch(
    usethis::with_project(dir, roxygen2md_local("parens", call = quote(roxygen2md())), quiet = TRUE),
    error = identity
  )
  expect_equal(cnd$call, quote(roxygen2md()))
})

test_that("roxygen2md() only adds parentheses to exported functions if there is a NAMESPACE", {
  run <- function(namespace) {
    dir <- tempfile("parens")
    dir.create(file.path(dir, "R"), recursive = TRUE)
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)

    writeLines(
      c("Package: pkg", "Version: 0.0.1", "Encoding: UTF-8", "Roxygen: list(markdown = FALSE)"),
      file.path(dir, "DESCRIPTION")
    )
    if (!is.null(namespace)) {
      writeLines(namespace, file.path(dir, "NAMESPACE"))
    }
    path <- file.path(dir, "R", "a.R")
    writeLines(
      c(
        "#' Uses `one`, `pkg::one`, `helper`, `pkg::helper` and `print.cls`",
        "one <- function() NULL",
        "helper <- function() NULL",
        "print.cls <- function(x, ...) NULL"
      ),
      path
    )

    suppressMessages(usethis::with_project(dir, roxygen2md_local("parens"), quiet = TRUE))
    readLines(path)[[1]]
  }

  expect_equal(
    run(c("S3method(print, cls)", "export(one)", "importFrom(stats, median)")),
    "#' Uses `one()`, `pkg::one()`, `helper`, `pkg::helper` and `print.cls`"
  )
  expect_equal(
    run("S3method(print, cls)"),
    "#' Uses `one`, `pkg::one`, `helper`, `pkg::helper` and `print.cls`"
  )
  # Exports by pattern are not known by name, and no NAMESPACE means no restriction
  all <- "#' Uses `one()`, `pkg::one()`, `helper()`, `pkg::helper()` and `print.cls()`"
  expect_equal(run("exportPattern(\"^[^.]\")"), all)
  expect_equal(run(NULL), all)

  expect_error(run("export("), "NAMESPACE")
})

test_that("parens_transformer() says when NAMESPACE exports no function", {
  dir <- tempfile("parens")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  path <- file.path(dir, "a.R")
  writeLines("one <- function() NULL", path)
  namespace <- file.path(dir, "NAMESPACE")

  writeLines("S3method(print, cls)", namespace)
  expect_message(parens_transformer(path, package = "pkg", namespace = namespace), "exports none")

  writeLines("export(one)", namespace)
  expect_no_message(parens_transformer(path, package = "pkg", namespace = namespace))
  expect_no_message(parens_transformer(path, package = "pkg", namespace = tempfile()))
})

test_that("parens_transformer() does not split a block at blank lines", {
  text <- c(
    "#' Uses `one`",
    "#' @param two Not `two`",
    "",
    "  ",
    "#' @examples",
    "#' `one`",
    "one <- function(two) NULL",
    "",
    "#' Uses `one`",
    "",
    "#' @noMd",
    "two <- function() NULL",
    "NULL",
    "#' Uses `one` and `two`",
    "# A plain comment does not end the block",
    "  # nor does this one",
    "#' @noMd",
    "NULL",
    "#' Uses `one` and `two`",
    "# plain",
    "NULL"
  )
  path <- tempfile("parens", fileext = ".R")
  writeLines(text, path)
  on.exit(unlink(path), add = TRUE)

  new_text <- parens_transformer(path, package = "pkg", namespace = tempfile())(text)

  expect_equal(new_text[c(1, 19)], c("#' Uses `one()`", "#' Uses `one()` and `two()`"))
  expect_equal(new_text[-c(1, 19)], text[-c(1, 19)])
})

test_that("parens scope leaves spans alone that the words before mark as an object", {
  functions <- "fun"

  for (word in parens_before_words) {
    text <- paste0("#' Returns ", word, " `fun` here.")
    expect_equal(markdownify(!!text, "parens", functions = functions), !!text)
  }

  expect_unchanged <- function(text) {
    expect_equal(markdownify(text, "parens", functions = functions), text)
  }

  expect_unchanged("A `fun`")
  expect_unchanged("like a base `fun`.")
  expect_unchanged("an S3-classed `fun`")
  expect_unchanged("an instance  of `fun`")
  expect_unchanged("#' it will default\n#' to `fun`.")
  expect_unchanged("#' An `fun`")
  expect_unchanged("is not a `fun`.")
  expect_unchanged("with CLASS  `fun`")
  expect_unchanged("an object of class `fun`")
  expect_unchanged("a column called `fun`")
  # Across lines
  expect_unchanged("#' with class\n#'   `fun`")
  expect_unchanged("  ##' a\n  ##' `fun`")

  # Only whole words directly before the span count
  expect_equal(
    markdownify("data `fun`, subclassed `fun`, a.b `fun`, a_ `fun`, a, `fun`, a (`fun`), class of `fun`", "parens", functions = functions),
    "data `fun()`, subclassed `fun()`, a.b `fun()`, a_ `fun()`, a, `fun()`, a (`fun()`), class of `fun()`"
  )
  expect_equal(
    markdownify("a call to `fun`, an x, `fun`, the result of `fun`, to `fun`", "parens", functions = functions),
    "a call to `fun()`, an x, `fun()`, the result of `fun()`, to `fun()`"
  )
  expect_equal(
    markdownify("See the function `fun`, the `fun` function, or call `fun`.", "parens", functions = functions),
    "See the function `fun()`, the `fun()` function, or call `fun()`."
  )
})

test_that("parens scope leaves spans alone that the words after mark as an object", {
  functions <- "fun"

  for (word in parens_after_words) {
    text <- paste0("#' The `fun` ", word, " is returned.")
    expect_equal(markdownify(!!text, "parens", functions = functions), !!text)
    text <- paste0("#' The `fun` ", word)
    expect_equal(markdownify(!!text, "parens", functions = functions), !!text)
  }

  expect_unchanged <- function(text) {
    expect_equal(markdownify(text, "parens", functions = functions), text)
  }

  expect_unchanged("the `fun` Object")

  # Whatever follows
  for (word in parens_after_words) {
    text <- paste0("#' For `fun` ", word, ", see below.")
    expect_equal(markdownify(!!text, "parens", functions = functions), !!text)
    text <- paste0("#' `fun` ", word, " returned by")
    expect_equal(markdownify(!!text, "parens", functions = functions), !!text)
  }
  for (probe in c("the files", "are", "do not", "to", "that are", "/ x", "\u2026", "\"x\"", "*x*", "`x`", "by.x")) {
    text <- paste0("#' `fun` values ", probe)
    expect_equal(markdownify(!!text, "parens", functions = functions), !!text)
  }
  expect_unchanged("in `fun` objects.\n#' More")
  expect_unchanged("in `fun` objects are returned")
  expect_unchanged("`fun` objects and more")
  expect_unchanged("`fun` objects (see below)")
  expect_unchanged("`fun` objects -- which")
  expect_unchanged("`fun` objects \u2014 which")
  expect_unchanged("`fun` objects \"x\" or `fun` columns 'x'")
  expect_unchanged("#' `fun` objects\n#' and more")
  expect_unchanged("`fun` columns of `y`")

  # "list" is not a head noun
  expect_equal(
    markdownify("`fun` lists the files, `fun` list, `fun` valuesx the", "parens", functions = functions),
    "`fun()` lists the files, `fun()` list, `fun()` valuesx the"
  )
  expect_unchanged("the `fun` package, the package `fun`, in `fun` packages")
  expect_unchanged("the `fun` S3 class, `fun` s4 objects, the `fun` R6\n#' class")
  expect_equal(
    markdownify("`fun` S3 dispatch, `fun` S3", "parens", functions = functions),
    "`fun()` S3 dispatch, `fun()` S3"
  )
  expect_unchanged("the `fun`  tibble.")
  expect_unchanged("the `fun` data\n#' frame")
  expect_unchanged("#' the `fun`\n#' class")

  # Only whole words directly after the span count
  expect_equal(
    markdownify("`fun` objective, `fun` classy, `fun` list_of, `fun` value.x, `fun`, object, `fun` data, `fun` is a class", "parens", functions = functions),
    "`fun()` objective, `fun()` classy, `fun()` list_of, `fun()` value.x, `fun()`, object, `fun()` data, `fun()` is a class"
  )
})

test_that("parens scope leaves spans alone that are followed by code", {
  functions <- "fun"

  expect_unchanged <- function(text) {
    expect_equal(markdownify(text, "parens", functions = functions), text)
  }

  expect_unchanged("`fun`$x")
  expect_unchanged("`fun`[1]")
  expect_unchanged("`fun`@slot")
  expect_unchanged("`fun`<- 1")
  expect_unchanged("`fun` <- 1")
  expect_unchanged("`fun`::x")
  expect_unchanged("adding `fun`s until")
  expect_unchanged("`fun`2 and `fun`_x")
  expect_unchanged("`fun`(x)")

  # Not code
  expect_equal(
    markdownify("`fun` (and `fun`), `fun` <-> x, `fun`<->x\n#' (see below)", "parens", functions = functions),
    "`fun()` (and `fun()`), `fun()` <-> x, `fun()`<->x\n#' (see below)"
  )

  expect_equal(
    markdownify("`fun`: x, `fun`< 1, `fun`-x, `fun`.", "parens", functions = functions),
    "`fun()`: x, `fun()`< 1, `fun()`-x, `fun()`."
  )
})

test_that("parens scope matches the length of fences and skips HTML blocks", {
  functions <- "fun"

  # A shorter fence does not close a longer one
  expect_equal(
    markdownify("#' ````\n#' ```\n#' `fun`\n#' ```\n#' `fun`\n#' ````\n#' `fun`", "parens", functions = functions),
    "#' ````\n#' ```\n#' `fun`\n#' ```\n#' `fun`\n#' ````\n#' `fun()`"
  )
  # A longer fence closes a shorter one
  expect_equal(
    markdownify("#' ~~~\n#' `fun`\n#' ~~~~~\n#' `fun`", "parens", functions = functions),
    "#' ~~~\n#' `fun`\n#' ~~~~~\n#' `fun()`"
  )
  expect_equal(
    markdownify("#' `fun`\n#'\n#' <pre>\n#' `fun`\n#' </pre>\n#'\n#'  <!-- `fun` -->\n#'\n#' `fun`", "parens", functions = functions),
    "#' `fun()`\n#'\n#' <pre>\n#' `fun`\n#' </pre>\n#'\n#'  <!-- `fun` -->\n#'\n#' `fun()`"
  )
})

test_that("parens scope keeps missing values", {
  expect_equal(
    markdownify(c("`fun`", NA), "parens", functions = "fun"),
    c("`fun()`", NA)
  )
  expect_equal(markdownify(NA_character_, "parens", functions = "fun"), NA_character_)
})

test_that("parens_transformer() excludes arguments of methods and wrapped functions", {
  text <- c(
    "Cls <- R6::R6Class(",
    "  \"Cls\",",
    "  public = list(",
    "    #' @description",
    "    #' Uses `one`, `two` and `three`",
    "    #' @param two Not `two`",
    "    first = function(one, two) NULL,",
    "",
    "    #' @description",
    "    #' Uses `one`, `two` and `three`",
    "    second = \\(three) NULL",
    "  )",
    ")",
    "",
    "#' Uses `one`, `two` and `three`",
    "wrapped <- wrap(function(two, default = function(one) NULL) NULL)",
    "",
    "#' Uses `one`, `two` and `three`",
    "one <- function() {",
    "  function(two) NULL",
    "}",
    "two <- function() NULL",
    "three <- function() NULL"
  )
  path <- tempfile("parens", fileext = ".R")
  writeLines(text, path)
  on.exit(unlink(path), add = TRUE)

  new_text <- parens_transformer(path, package = "pkg", namespace = tempfile())(text)

  expect_equal(
    new_text[c(5, 6, 10, 15, 18)],
    c(
      "    #' Uses `one`, `two` and `three()`",
      "    #' @param two Not `two`",
      "    #' Uses `one()`, `two()` and `three`",
      "#' Uses `one()`, `two` and `three()`",
      "#' Uses `one()`, `two()` and `three()`"
    )
  )
  expect_equal(new_text[-c(5, 10, 15, 18)], text[-c(5, 10, 15, 18)])
})

test_that("roxygen2md() only hints at a stricter scope where one exists", {
  run <- function(scope) {
    dir <- tempfile("parens")
    dir.create(file.path(dir, "R"), recursive = TRUE)
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    writeLines(
      c("Package: pkg", "Version: 0.0.1", "Encoding: UTF-8", "Roxygen: list(markdown = FALSE)"),
      file.path(dir, "DESCRIPTION")
    )
    writeLines("one <- function() NULL", file.path(dir, "R", "a.R"))

    paste(
      capture.output(
        usethis::with_project(dir, roxygen2md_local(scope), quiet = FALSE),
        type = "message"
      ),
      collapse = "\n"
    )
  }

  expect_match(run("indent"), "stricter")
  expect_no_match(run("parens"), "stricter")
  expect_match(run("parens"), "Review the changes carefully")
})

test_that("parens scope does not carry an article across sentences, list items or tags", {
  functions <- "fun"

  expect_equal(
    markdownify("Returns a value. `fun` is called, an x.y `fun`, a v1.2 `fun`", "parens", functions = functions),
    "Returns a value. `fun()` is called, an x.y `fun`, a v1.2 `fun`"
  )
  expect_equal(
    markdownify("#' - a\n#' - `fun` does\n#' * an\n#' * `fun` does\n#' 1. a\n#' 2. `fun` does", "parens", functions = functions),
    "#' - a\n#' - `fun()` does\n#' * an\n#' * `fun()` does\n#' 1. a\n#' 2. `fun()` does"
  )
  expect_equal(
    markdownify(
      c("#' @param a `fun` is called", "#' @param name `fun` is called", "  #' @field class `fun` is called", "@slot an `fun`", "#' @describeIn a `fun`"),
      "parens",
      functions = functions
    ),
    c("#' @param a `fun()` is called", "#' @param name `fun()` is called", "  #' @field class `fun()` is called", "@slot an `fun()`", "#' @describeIn a `fun()`")
  )
  # A name on the next line is not recognized
  text <- "#' @param\n#'   a `fun` does"
  expect_equal(markdownify(text, "parens", functions = functions), text)
  expect_equal(
    markdownify("#' @param\n#'   x `fun` does", "parens", functions = functions),
    "#' @param\n#'   x `fun()` does"
  )
  # The prose after the tag still counts
  text <- c("#' @param x a `fun`", "#' @return a `fun`", "#' @return An object of class `fun`", "#' @param x\n#'   a `fun`")
  expect_equal(markdownify(text, "parens", functions = functions), text)
  expect_equal(
    markdownify(c("#' @return `fun`", "#' @details class\n#' @return `fun`"), "parens", functions = functions),
    c("#' @return `fun()`", "#' @details class\n#' @return `fun()`")
  )
})

test_that("parens scope treats a logical missing value like the other scopes", {
  expect_equal(markdownify(NA, "parens", functions = "fun"), markdownify(NA, "simple"))
  expect_equal(markdownify(NA, "parens", functions = "fun"), NA_character_)
})

test_that("parens scope treats each list item as a paragraph of its own", {
  functions <- c("fun", "gun")

  text <- "#' * `fun` objects\n#' * `gun` columns\n#' * something else"
  expect_equal(markdownify(text, "parens", functions = functions), text)
  text <- "#' 1. `fun` objects\n#' 2) `gun` values\n#' - the rest\n#' + `fun` vectors\n#'     * the nested"
  expect_equal(markdownify(text, "parens", functions = functions), text)

  # A Markdown list as the full scope writes it for an Rd list
  md <- "#' - `fun` objects\n#' - `gun` columns\n#' - something else\n#' - `fun` does this"
  expect_equal(
    markdownify(md, "parens", functions = functions),
    sub("`fun` does", "`fun()` does", md, fixed = TRUE)
  )

  # Items are prose, also when nested deeply or after a line of text
  expect_equal(
    markdownify("#' Text\n#' - `fun` does\n#'     - `gun` does\n#'       more `fun`", "parens", functions = functions),
    "#' Text\n#' - `fun()` does\n#'     - `gun()` does\n#'       more `fun()`"
  )
  # A continuation paragraph indented by four columns is taken for a code block
  expect_equal(
    markdownify("#' 1.  `fun` does\n#'\n#'     `fun` continues\n#'\n#'    `fun` continues", "parens", functions = functions),
    "#' 1.  `fun()` does\n#'\n#'     `fun` continues\n#'\n#'    `fun()` continues"
  )
})
