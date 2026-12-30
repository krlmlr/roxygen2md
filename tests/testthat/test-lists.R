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
  expect_equal(convert_lists("\\itemize{\n\\item a\n}\n @return b"), "* a\n @return b")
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
  expect_equal(convert_lists("\t\\itemize{\n\t\\item a\n\t}"), "\t* a")

  # Four or more columns relative to the text before the list would not be a list in Markdown
  expect_equal(convert_lists("Text\n   \\itemize{\\item a}"), "Text\n   * a")
  expect_equal(convert_lists("Text\n    \\itemize{\\item a}"), "Text\n* a")
  expect_equal(convert_lists("  Text\n\n        \\itemize{\\item a}"), "  Text\n\n  * a")
})

test_that("convert_lists() leaves lists unchanged that would be code in Markdown", {
  # The list is indented by four or more columns relative to the least indented line,
  # and the text before it is too close to move the list there.
  input <- c(
    "#' @details Intro\n#'   more text:\n#'     \\itemize{\n#'       \\item a\n#'     }",
    "#' @details\n#'   more text:\n#'     \\itemize{\n#'       \\item a\n#'     }",
    "#' @return A value\n#'   more text:\n#'\n#'     \\itemize{\n#'       \\item a\n#'     }",
    "#' Title\n#'\n#'   Description:\n#'     \\itemize{\n#'       \\item a\n#'     }",
    "#' @param x Text\n#'    more text:\n#'      \\itemize{\\item a}",
    "Text\n more text:\n    \\itemize{\\item a}",
    "\t\\itemize{\n\\item a\n}",
    # The text before the list is indented by four or more columns itself
    "#' @return A value\n#'   with\n#'     deeper text\n#'       \\itemize{\n#'         \\item a\n#'       }",
    "#' @details\n#'     text:\n#' \\itemize{\n#'   \\item a\n#' }",
    "#' Title\n#'\n#'     text:\n#'         \\itemize{\\item a}",
    # In a roxygen comment, only one space after the prefix is not indentation
    "#'  Title\n#'\n#'  Description:\n#'     \\itemize{\n#'       \\item a\n#'     }"
  )

  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)

  expect_equal(
    convert_lists("#'  Title\n#'\n#'  Description:\n#'    \\itemize{\n#'      \\item a\n#'    }"),
    "#'  Title\n#'\n#'  Description:\n#'    * a"
  )
  expect_equal(convert_lists("     \\itemize{\n       \\item a\n     }"), "     * a")

  # Three columns are fine, and so is a list that can move to the text before it
  expect_equal(
    convert_lists("#' @details Intro\n#'   more text:\n#'    \\itemize{\n#'      \\item a\n#'    }"),
    "#' @details Intro\n#'   more text:\n#'    * a"
  )
  expect_equal(
    convert_lists("#' @details Intro\n#'   more text:\n#'       \\itemize{\n#'         \\item a\n#'       }"),
    "#' @details Intro\n#'   more text:\n#'   * a"
  )
  expect_equal(
    convert_lists("#' @details \\preformatted{\n#'       f(x)\n#' } Arguments: \\itemize{\n#'   \\item a\n#' }"),
    "#' @details \\preformatted{\n#'       f(x)\n#' } Arguments:\n#' * a"
  )
  expect_equal(
    convert_lists("#' @param x Text:\n#'        \\itemize{\n#'          \\item a\n#'        }"),
    "#' @param x Text:\n#' * a"
  )
})

test_that("convert_lists() moves a list that opens a tag right after the prefix", {
  # roxygen2 takes the indentation off the first line of a tag,
  # and off the other lines only if no blank line follows
  expect_equal(
    convert_lists("#' @param x\n#'   \\itemize{\n#'     \\item a\n#'     \\item b\n#'   }\n#' @return y"),
    "#' @param x\n#' * a\n#' * b\n#' @return y"
  )
  expect_equal(
    convert_lists("#' @field x\n#'    \\itemize{\n#'      \\item a\n#'        more\n#'\n#'      \\item b\n#'    }\n#'\n#' After."),
    "#' @field x\n#' * a\n#'   more\n#'\n#' * b\n#'\n#' After."
  )
  expect_equal(
    convert_lists("#' @return\n#'\n#'       \\enumerate{\n#'         \\item a\n#'       }\n#' After."),
    "#' @return\n#'\n#' 1. a\n#'\n#' After."
  )
  # In the title
  expect_equal(
    convert_lists("#'    \\itemize{\n#'      \\item a\n#'    }\n#'\n#' Description."),
    "#' * a\n#'\n#' Description."
  )
  expect_equal(convert_lists("#'      \\itemize{\n#'        \\item a\n#'      }"), "#' * a")

  # The text after the list would become part of the last item
  input <- c(
    "#' @param x\n#'   \\itemize{\n#'     \\item a\n#'     \\item b\n#'   }\n#'   After.",
    "#' @field x\n#'   \\itemize{\n#'     \\item a\n#'   }\n#'\n#'   After.",
    "#' @slot x\n#'    \\itemize{\\item a}\n#'    After."
  )
  expect_equal(convert_lists(input), input)

  # Text on the line of the tag or before the list: the list does not open the tag
  expect_equal(
    convert_lists("#' @param x Text:\n#'   \\itemize{\n#'     \\item a\n#'   }\n#'   After."),
    "#' @param x Text:\n#'   * a\n#'\n#'   After."
  )
  expect_equal(
    convert_lists("#' @param x\n#'   Text: \\itemize{\n#'     \\item a\n#'   }"),
    "#' @param x\n#'   Text:\n#'   * a"
  )
  # Without a prefix, nothing is known about tags
  expect_equal(convert_lists("@param x\n  \\itemize{\n    \\item a\n  }"), "@param x\n  * a")
})

test_that("convert_lists() leaves a list that opens a tag with a name unchanged if it would lose its shape", {
  # roxygen2 takes off the indentation that all lines after the first share,
  # which would move the nested list or the continuation line out of the item
  input <- c(
    "#' @param x\n#'   \\itemize{\n#'     \\item aa\n#'       \\enumerate{\n#'         \\item n1\n#'         \\item n2\n#'       }\n#'   }",
    "#' @field z \\itemize{\n#'     \\item aa\n#'       more\n#'   }\n#' @return x",
    "#' @slot s\n#' \\enumerate{\n#'   \\item aa\n#'   \\itemize{\\item n1}\n#' }\n#'",
    "#' @param `a b`\n#'   \\itemize{\n#'     \\item aa\n#'       more\n#'   }"
  )
  expect_equal(convert_lists(input), input)

  # Another line right after the prefix, or a blank line, keeps the shape
  expect_equal(
    convert_lists("#' @param x\n#'   \\itemize{\n#'     \\item aa\n#'       \\enumerate{\n#'         \\item n1\n#'       }\n#'     \\item bb\n#'   }"),
    "#' @param x\n#' * aa\n#'   1. n1\n#' * bb"
  )
  expect_equal(
    convert_lists("#' @field z \\itemize{\n#'     \\item aa\n#'       more\n#'   }\n#' After."),
    "#' @field z\n#' * aa\n#'   more\n#'\n#' After."
  )
  expect_equal(
    convert_lists("#' @param x\n#'   \\itemize{\n#'     \\item aa\n#'\n#'       more\n#'   }"),
    "#' @param x\n#' * aa\n#'\n#'   more"
  )
  expect_equal(convert_lists("#' @param x\n#'   \\itemize{\\item aa}\n#'\n#' @return y"), "#' @param x\n#' * aa\n#'\n#' @return y")

  # Other tags keep the indentation of the list
  expect_equal(
    convert_lists("#' @return\n#'   \\itemize{\n#'     \\item aa\n#'       more\n#'   }\n#'   After."),
    "#' @return\n#'   * aa\n#'     more\n#'\n#'   After."
  )
  expect_equal(
    convert_lists("#' @section Two words:\n#'   \\itemize{\n#'     \\item aa\n#'     \\enumerate{\\item n1}\n#'   }"),
    "#' @section Two words:\n#'   * aa\n#'     1. n1"
  )
})

test_that("convert_lists() never writes a list flush against the prefix", {
  # roxygen2 takes one space off each line that has one, the list would lose its nesting
  expect_equal(
    convert_lists("#'@section Axis limits:\n#'\\itemize{\n#'  \\item aa\n#'  \\itemize{\n#'    \\item n1\n#'  }\n#'  \\item bb\n#'\n#'  para\n#'}\n#'@return x"),
    "#'@section Axis limits:\n#' * aa\n#'   * n1\n#' * bb\n#'\n#'   para\n#'@return x"
  )
  expect_equal(convert_lists("#'Title\n#'\n#'Text:\n#'\\enumerate{\\item a}"), "#'Title\n#'\n#'Text:\n#' 1. a")
  expect_equal(
    convert_lists("##'@details Text: \\itemize{\\item a} more"),
    "##'@details Text:\n##' * a\n##'\n##' more"
  )

  # Without a prefix, the text is taken as it is
  expect_equal(convert_lists("Text:\n\\itemize{\\item a}"), "Text:\n* a")
})

test_that("convert_lists() sees tags where roxygen2 sees them", {
  # After more than one space, `@` starts text
  expect_equal(
    convert_lists("#' @details\n#'   @foo is text\n#' \\itemize{\n#'   \\item a\n#'   @bar too\n#' }"),
    "#' @details\n#'   @foo is text\n#' * a\n#'   @bar too"
  )
  expect_equal(
    convert_lists("#'@examples\n#'\\itemize{\\item a}\n#'@details\n#' \\itemize{\\item b}\n#'  @examples\n#' \\itemize{\\item c}"),
    "#'@examples\n#'\\itemize{\\item a}\n#'@details\n#' * b\n#'\n#'  @examples\n#' * c"
  )

  input <- c(
    "#' @evalNamespace f(\"\\itemize{\\item a}\")",
    "#' @rawNamespace \\itemize{\\item a}",
    "#' \\itemize{\n#'   \\item a\n#' @param x b\n#' }"
  )
  expect_equal(convert_lists(input), input)
})

test_that("convert_lists() leaves lists with a blank line in the title or the description unchanged", {
  input <- c(
    "#' \\itemize{\n#'   \\item a\n#'\n#'   \\item b\n#' }",
    "#' Title\n#'\n#' \\itemize{\n#'   \\item a\n#'\n#'   \\item b\n#' }\n#'\n#' @details D"
  )
  expect_equal(convert_lists(input), input)
})

test_that("convert_lists() leaves lists unchanged that follow a Markdown list in the same section", {
  input <- c(
    "#' @details\n#' * md item\n#'   continued\n#' \\itemize{\n#'   \\item a\n#' }",
    "#' @details\n#' 1. md item\n#'\n#'    continued\n#'\n#' \\enumerate{\n#'   \\item a\n#' }",
    "- md item\n\n\\itemize{\\item a}",
    "- md item\n\n  Text.\n\n\\itemize{\\item a}"
  )
  expect_equal(convert_lists(input), input)

  # Text after a blank line that is not indented like the text of the item ends the Markdown list
  expect_equal(
    convert_lists("- md item\n\nText.\n\n\\itemize{\\item a}"),
    "- md item\n\nText.\n\n* a"
  )
  expect_equal(
    convert_lists("#' @details\n#' - md\n#'   more\n#'\n#' Text.\n#'\n#' More.\n#'\n#' \\enumerate{\n#'   \\item a\n#' }"),
    "#' @details\n#' - md\n#'   more\n#'\n#' Text.\n#'\n#' More.\n#'\n#' 1. a"
  )

  # A tag starts a new section, and markers in code are not items
  expect_equal(
    convert_lists("#' @details\n#' * md item\n#' @return\n#' \\itemize{\\item a}"),
    "#' @details\n#' * md item\n#' @return\n#' * a"
  )
  expect_equal(
    convert_lists("```\n- code\n```\nText `a`\n\\itemize{\\item a}"),
    "```\n- code\n```\nText `a`\n* a"
  )
})

test_that("convert_lists() leaves blocks with @noMd and text that is not Markdown unchanged", {
  input <- c(
    "#' Title\n#'\n#' @details\n#' \\itemize{\\item a}\n#' @noMd",
    "#' @noMd\n#' @return\n#' \\itemize{\n#'   \\item a\n#' }",
    "#' @usage f(\\itemize{\\item a})",
    "#' @rawRd \\itemize{\\item a}\n#' \\enumerate{\\item b}",
    "#' @evalRd c(\n#'   \"\\itemize{\\item a}\"\n#' )",
    "#' @eval f(\"\\itemize{\\item a}\")"
  )
  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)

  # The braces in such text do not count, and @md does not prevent the conversion
  expect_equal(
    convert_lists("#' @md\n#' @usage f(\"{\")\n#' @rawRd }}\n#' @eval g(\"\\itemize{\")\n#' @details\n#' \\itemize{\\item a}"),
    "#' @md\n#' @usage f(\"{\")\n#' @rawRd }}\n#' @eval g(\"\\itemize{\")\n#' @details\n#' * a"
  )
})

test_that("convert_lists() leaves text in an unknown encoding unchanged without a warning", {
  input <- c("\xfc", "\xfc \\itemize{\\item a}", "\xfc\n#' \\itemize{\n#'   \\item a\n#' }")
  expect_no_warning(expect_identical(convert_lists(input), input))
  expect_no_warning(expect_identical(has_rd_list(input), c(FALSE, TRUE, TRUE)))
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
    convert_lists("\\itemize{\\item{a}{b}}\n\\itemize{\\item c}\n\\describe{\\item{d}{e}}"),
    "\\itemize{\\item{a}{b}}\n* c\n\n\\describe{\\item{d}{e}}"
  )
  expect_equal(convert_lists("\\} \\itemize{\\item \\{ a}"), "\\}\n* \\{ a")
})

test_that("convert_lists() leaves text with unbalanced braces unchanged", {
  input <- c(
    # The first closing brace ends the list
    "\\itemize{\n  \\item a }\n  \\item b\n}",
    "#' \\itemize{\n#'   \\item a }\n#'   \\item b\n#' }",
    "} \\itemize{\\item a}",
    "\\itemize{\\item a}\n\\enumerate{\\item b",
    "\\itemize{\\item a}\n{"
  )

  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)

  # Only the block of roxygen comments with the stray brace is affected
  expect_equal(
    transform_roxy_lines(c("#' \\itemize{\\item a}", "#' }", "f <- 1", "#' \\itemize{\\item b}"), "full"),
    c("#' \\itemize{\\item a}", "#' }", "f <- 1", "#' * b")
  )
})

test_that("convert_lists() leaves lists with verbatim text over several lines unchanged", {
  input <- c(
    "\\itemize{\n  \\item a\n    \\preformatted{\n  b\n      c\n    }\n}",
    "\\itemize{\n  \\item a\n  \\itemize{\n    \\item \\verb{b\n  c}\n  }\n}",
    "\\enumerate{\n  \\item{\\deqn{a\n  b}}\n}",
    "\\itemize{\n  \\item \\dontrun{\n  a\n  }\n}"
  )

  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)

  expect_equal(
    convert_lists("\\itemize{\n  \\item \\preformatted{a  b} and \\verb{c}\n    d\n}"),
    "* \\preformatted{a  b} and \\verb{c}\n  d"
  )
})

test_that("convert_lists() leaves lists unchanged if the text of an item would be Markdown markup", {
  starts <- c("# a", "###### a", "> a", "- a", "* a", "+ a", "1. a", "12) a", "---", "* * *", "___", "===", "```", "~~~ r")
  input <- c(
    paste0("\\itemize{\n  \\item ", starts, "\n}"),
    paste0("\\itemize{\n  \\item{", starts, "}\n}"),
    paste0("\\enumerate{\n  \\item a\n    ", starts, "\n}"),
    paste0("\\itemize{\n  \\item a\n  \\itemize{\n    \\item b\n      ", starts, "\n  }\n}"),
    paste0("#' @details\n#' \\itemize{\n#'   \\item a\n#' } ", starts),
    # Indented code after a blank line
    "\\itemize{\n  \\item a\n\n        b\n    c\n}"
  )

  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)

  # The same characters elsewhere are text
  expect_equal(
    convert_lists("\\itemize{\n  \\item #a -b 1.5 *c* >=\n    a - b # c\n    #d\n    -e\n    2.5\n    == f\n}"),
    "* #a -b 1.5 *c* >=\n  a - b # c\n  #d\n  -e\n  2.5\n  == f"
  )
})

test_that("convert_lists() leaves lists next to Markdown lists unchanged", {
  input <- c(
    "\\itemize{\n  \\item a\n}\n* b",
    "\\itemize{\n  \\item a\n}\n\n- b",
    "\\enumerate{\n  \\item a\n}\n2. b",
    "- a\n\\itemize{\n  \\item b\n}",
    "1. a\n\n\\enumerate{\n  \\item b\n}",
    "#' @details\n#' * a\n#' \\itemize{\n#'   \\item b\n#' }"
  )

  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)
})

test_that("convert_lists() leaves code unchanged", {
  input <- c(
    "#' Title\n#'\n#' @examples\n#' cat('\\itemize{\\item a}')\n#' \\itemize{\n#'   \\item b\n#' }",
    "#' Title\n#'\n#' @examplesIf interactive()\n#' cat('\\itemize{\\item a}')",
    "#' @details\n#' ```\n#' \\itemize{\\item a}\n#' ```",
    "#' @details\n#' ~~~r\n#' \\itemize{\n#'   \\item a\n#' }\n#' ~~~\n#' Text",
    "```\n\\itemize{\\item a}",
    "Use `\\itemize{\\item a}` or ``\\enumerate{\\item `b`}`` for lists"
  )

  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)
})

test_that("convert_lists() ignores the braces in code", {
  expect_equal(
    convert_lists("#' @return\n#' \\itemize{\n#'   \\item `{` and `\\itemize{`\n#' }\n#' @examples\n#' if (a) {\n#' @export"),
    "#' @return\n#' * `{` and `\\itemize{`\n#' @examples\n#' if (a) {\n#' @export"
  )
  expect_equal(
    convert_lists("```\n}\n```\n\\itemize{\n  \\item a\n}"),
    "```\n}\n```\n* a"
  )
  expect_equal(
    convert_lists("#' @examples\n#' cat('\\itemize{')\n#' @details\n#' \\itemize{\\item a}"),
    "#' @examples\n#' cat('\\itemize{')\n#' @details\n#' * a"
  )
})

test_that("convert_lists() leaves lists unchanged if the text after them would join the last item", {
  input <- c(
    "\\itemize{\n  \\item a\n  \\item b\n}\n  continued text",
    "#' @details\n#' \\itemize{\n#'   \\item a\n#' }\n#'\n#'    continued text",
    "\\enumerate{\n  \\item a\n}\n\ttext",
    # After a nested list
    "\\itemize{\n\\item{a\nmore\n\\itemize{\\item b}\n  tail text}\n}",
    "\\itemize{\n  \\item a\n    more\n    \\itemize{\n      \\item b\n    }\n\n      tail text\n}"
  )

  expect_equal(convert_lists(input), input)
  expect_equal(markdownify(input), input)

  expect_equal(convert_lists("  \\itemize{\n    \\item a\n  }\n   text"), "  * a\n\n   text")
  expect_equal(convert_lists("\\itemize{\n  \\item a\n}   text\n   more"), "* a\n\ntext\n   more")
  expect_equal(
    convert_lists("\\itemize{\n\\item{a\n  more\n  \\itemize{\\item b}\n  tail text}\n}"),
    "* a\n  more\n  * b\n\n  tail text"
  )
})

test_that("convert_lists() leaves lists unchanged if Markdown markup follows them", {
  starts <- c("---", "===", "# a", "> a", "| a | b |", "<div>", "</div>", "<!-- a -->", "<br/>", "```")
  input <- c(
    paste0("#' @details\n#' \\itemize{\n#'   \\item a\n#' }\n#' ", starts),
    paste0("\\itemize{\n  \\item a\n  ", starts, "\n}"),
    paste0("\\itemize{\n  \\item ", starts[-(1:4)], "\n}")
  )

  expect_equal(convert_lists(input), input)

  # After a blank line, the markup is the same with and without the list
  expect_equal(
    convert_lists(paste0("\\itemize{\n  \\item a\n}\n\n", starts)),
    paste0("* a\n\n", starts)
  )
  expect_equal(
    convert_lists(paste0("#' @details\n#' \\itemize{\n#'   \\item a\n#' }\n#'\n#' ", starts)),
    paste0("#' @details\n#' * a\n#'\n#' ", starts)
  )

  # Links and comparisons are text
  expect_equal(
    convert_lists("\\itemize{\n  \\item <https://example.com>\n    <a@example.com> or\n    < 1\n}\n<https://example.com>"),
    "* <https://example.com>\n  <a@example.com> or\n  < 1\n\n<https://example.com>"
  )
})

test_that("convert_lists() ignores code on the line of the examples tag", {
  expect_equal(
    convert_lists("#' @details\n#' \\itemize{\\item a}\n#' @examples \\dontrun{\n#' f()\n#' }"),
    "#' @details\n#' * a\n#' @examples \\dontrun{\n#' f()\n#' }"
  )
  expect_equal(
    convert_lists("#' @details\n#' \\itemize{\\item a}\n#' @examplesIf identical(x, '}')\n#' f('{')"),
    "#' @details\n#' * a\n#' @examplesIf identical(x, '}')\n#' f('{')"
  )

  input <- "#' @examples cat('\\itemize{\\item a}')"
  expect_equal(convert_lists(input), input)
})

test_that("convert_lists() pairs code fences by character and length", {
  input <- c(
    "````\n```\n\\itemize{\\item a}\n```\n````",
    "```\n~~~\n\\itemize{\\item a}\n```",
    "~~~~ r\n\\itemize{\\item a}\n~~~\n\\itemize{\\item b}\n~~~~~",
    "```\n``` r\n\\itemize{\\item a}\n```"
  )
  expect_equal(convert_lists(input), input)

  expect_equal(
    convert_lists("~~~\n}\n```\n~~~\n````\n```\n{\n````\n\\itemize{\\item a}"),
    "~~~\n}\n```\n~~~\n````\n```\n{\n````\n* a"
  )
})

test_that("convert_lists() ends an open code fence at the next tag", {
  expect_equal(
    convert_lists("#' @details\n#' ```\n#' {\n#' @examples a\n#' @return\n#' \\itemize{\\item b}"),
    "#' @details\n#' ```\n#' {\n#' @examples a\n#' @return\n#' * b"
  )

  input <- "#' ```\n#' \\itemize{\\item a}\n#' @examples \\itemize{\\item b}"
  expect_equal(convert_lists(input), input)
})

test_that("convert_lists() keeps lists apart that follow each other", {
  expect_equal(
    convert_lists("\\itemize{\\item a}\n\\itemize{\\item b}\n\n\\itemize{\\item c}\n\\enumerate{\\item d}\n\\enumerate{\\item e\n\\item f}"),
    "* a\n- b\n\n* c\n1. d\n1) e\n2) f"
  )
  expect_equal(
    convert_lists("\\itemize{\n\\item a\n  \\enumerate{\\item b}\n  \\enumerate{\\item c}\n}\n\\itemize{\\item d}"),
    "* a\n  1. b\n  1) c\n- d"
  )
  expect_equal(
    convert_lists("\\itemize{\\item a}\ntext\n\\itemize{\\item b}\n\\itemize{\\item{c}{d}}\n\\itemize{\\item e}"),
    "* a\n\ntext\n* b\n\n\\itemize{\\item{c}{d}}\n* e"
  )
})

test_that("convert_lists() keeps lists apart that roxygen2 joins in the details", {
  # roxygen2 appends `@details` to the paragraphs after the description
  expect_equal(
    convert_lists("#' Title\n#'\n#' Description.\n#'\n#' \\itemize{\n#'   \\item a\n#' }\n#'\n#' @details\n#' \\itemize{\n#'   \\item b\n#' }"),
    "#' Title\n#'\n#' Description.\n#'\n#' * a\n#'\n#' @details\n#' - b"
  )
  expect_equal(
    convert_lists("#' @return\n#' \\itemize{\\item a}\n#' @details \\itemize{\\item b}\n#' @param x\n#' \\itemize{\\item c}"),
    "#' @return\n#' * a\n#' @details\n#' - b\n#' @param x\n#' * c"
  )

  input <- "#' Title\n#'\n#' Description.\n#'\n#' - a\n#'\n#' @details\n#' \\itemize{\n#'   \\item b\n#' }"
  expect_equal(convert_lists(input), input)
})

test_that("convert_lists() keeps Windows line endings", {
  # Mixed line endings become Unix line endings if a list is converted
  expect_equal(convert_lists("Text:\r\n\\itemize{\n  \\item a\r\n}\nMore\r\n"), "Text:\n* a\n\nMore\n")
  expect_equal(convert_lists("a\r\n\\itemize{\\item b}\n"), "a\n* b\n")

  expect_equal(
    convert_lists("Text:\r\n\\itemize{\r\n  \\item a\r\n  \\item{b}\r\n}\r\nMore\r\n"),
    "Text:\r\n* a\r\n* b\r\n\r\nMore\r\n"
  )
  expect_equal(
    markdownify("#' @details\r\n#' \\enumerate{\r\n#'   \\item \\code{a}\r\n#'     b\r\n#' }"),
    "#' @details\r\n#' 1. `a`\r\n#'    b"
  )

  unchanged <- c(
    "\\itemize{\r\n  \\item{a}{b}\r\n}\nc",
    # Other carriage returns are not understood
    "a\r\r\n\\itemize{\\item a}\r\n",
    "a\r\\itemize{\\item a}\r\n"
  )
  expect_equal(convert_lists(unchanged), unchanged)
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

test_that("transform_roxy_lines() converts blocks without lists together, as before", {
  # The markup that spans the first and the third block is converted as in a file without lists
  input <- c(
    "#' \\emph{a",
    "f <- 1",
    "#' \\itemize{\\item \\code{b}}",
    "g <- 1",
    "#' c}",
    "h <- 1",
    "#' @examples",
    "#' \\itemize{\\item d}"
  )

  expect_equal(
    transform_roxy_lines(input, "full"),
    c("#' *a", "f <- 1", "#' * `b`", "g <- 1", "#' c*", "h <- 1", "#' @examples", "#' \\itemize{\\item d}")
  )
})
