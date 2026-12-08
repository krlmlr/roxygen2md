#' Convert text to Markdown
#'
#' @description
#' Converts a character vector from Rd to Markdown.
#'
#' @param text A character vector containing `.Rd` style annotations.
#' @inheritParams roxygen2md
#' @param functions A character vector of function names, required with `scope = "parens"` and ignored otherwise.
#'   Qualified names of the form `pkg::name` are matched literally.
#'
#' @return The same vector with `.Rd` style annotations converted to Markdown style annotations.
#' @export
#'
#' @examples
#' text <- c(
#'   "Both \\emph{italics} and \\bold{bold} text.",
#'   paste0("We can also convert code: \\", "code{\\", "link{identity}}.")
#' )
#'
#' text
#' markdownify(text)
#'
#' # Append parentheses to the names of known functions
#' markdownify(
#'   "Calls `fun` on `x`, see also `pkg::other` and `fun()`.",
#'   scope = "parens",
#'   functions = c("fun", "pkg::other")
#' )
#'
markdownify <- function(text, scope = c("full", "simple", "unlink", "indent", "parens", "none"), functions = NULL) {
  scope <- match.arg(scope)

  if (scope == "parens") {
    check_functions(functions)
  }

  #' @description
  #' The `scope` argument controls the depth of the transformation.
  #'
  #' With `scope = "none"`, no transformations are carried out.
  #' The only effect is that Markdown is enabled for this package.
  #'
  #' With `scope = "simple"`, the following elements are converted:
  simple_transformers <- c(
    #'
    #' - `\\code{}`
    convert_code,
    #'
    #' - `\\emph{}`
    convert_emph,
    #'
    #' - `\\bold{}` and `\\strong{}`
    convert_bold,
    #'
    #' - `\\href{}`
    convert_href,
    #'
    #' - `\\url{}`
    convert_url,
    NULL
  )

  #'
  #' With `scope = "full"`, the following elements are converted in addition:
  full_transformers <- c(
    #' @description
    #' - `\\code{\\link{}}` and `\\link{}`, with `[]` options
    convert_local_links,
    convert_special_alien_links,
    convert_package_alien_links,
    convert_alias_links,
    convert_alien_links,
    convert_non_code_links,
    convert_non_code_special_alien_links,
    convert_non_code_package_alien_links,
    convert_non_code_alias_links,
    convert_non_code_alien_links,
    #'
    #' - `\\linkS4class{}`
    convert_S4_code_links,
    convert_S4_code_links,
    convert_S4_links,
    NULL
  )

  # Lists are converted last, when the text of their items is already Markdown
  list_transformers <- c(
    #'
    #' - `\\itemize{}` and `\\enumerate{}`, to Markdown lists.
    #'   Both `\\item text` and `\\item{text}` are understood, also in nested lists.
    #'   A list that contains anything else, such as `\\item{term}{definition}`,
    #'   or whose braces do not match, is left unchanged, and so is `\\describe{}`.
    convert_lists,
    NULL
  )

  #'
  #' With `scope = "unlink"`, _only_ the following elements are translated:
  unlink_transformers <- c(
    #'
    #' - `\\link{...}` to `...`
    remove_link,
    NULL
  )

  #'
  #' With `scope = "indent"`, `@param` and `@return` tags spanning multiple lines are indented with two spaces.
  #'
  indent_transformers <- c(
    indent_param_return,
    NULL
  )

  #' With `scope = "parens"`, _only_ the following is done:
  #' `()` is appended to Markdown code spans that consist of nothing but the name of a known function,
  #' so that `` `fun` `` becomes `` `fun()` ``.
  #' The known functions are those passed in the `functions` argument,
  #' [roxygen2md()] passes the functions defined in the package.
  #' The same name can also stand for a class, a column or another object, which cannot be told apart in general:
  #' review the result.
  #' A code span is left alone if
  #'
  #' - it contains anything but a single name or `pkg::name`, including a name that already carries parentheses,
  #' - its name is not a known function,
  #' - its name is documented with `@param` in the same element of `text`,
  #' - it uses more than one backtick as delimiter,
  #' - it is the text of a link such as `` [`fun`] `` or `` [`fun`][topic] ``,
  #' - it is directly followed by `(`, `$`, `[`, `@`, `::`, a letter or a digit,
  #' - it is followed by `<-`, directly or after whitespace,
  #' - it follows "a" or "an", directly or after one more word,
  #' - the words before it say what the name stands for,
  #'   such as "class", "column", "object", "variable", "argument", "called", "named", "instance of" or "defaults to",
  #' - the word after it says what the name stands for,
  #'   such as "object", "class", "column", "tibble", "data frame" or "vector",
  #'   or their plural, unless that reads as a verb as in "`fun` values the first match",
  #' - it lives in a paragraph that starts with `<`, such as an HTML block,
  #' - it lives in a fenced or indented code block,
  #'   which includes a paragraph that continues a list item after a blank line, indented by four or more columns,
  #' - it lives in a paragraph that contains a backslash-escaped backtick or an Rd macro with arguments
  #'   such as `\\code{}` or `\\link{}`,
  #' - it belongs to a tag other than `@title`, `@description`, `@details`, `@param`, `@return`, `@returns`,
  #'   `@section`, `@seealso`, `@note`, `@format`, `@field`, `@slot` and `@describeIn`,
  #' - `@noMd` occurs in the same element of `text`.
  #'
  parens_transformers <- c(
    function(text) add_parens(text, functions),
    NULL
  )

  if (scope == "full") {
    transformers <- c(full_transformers, simple_transformers, list_transformers)
  } else if (scope == "simple") {
    transformers <- c(simple_transformers)
  } else if (scope == "unlink") {
    transformers <- c(unlink_transformers)
  } else if (scope == "indent") {
    transformers <- c(indent_transformers)
  } else if (scope == "parens") {
    transformers <- c(parens_transformers)
  } else {
    transformers <- list()
  }

  transform_element <- function(elem) {
    Reduce(
      function(txt, transformer) transformer(txt),
      transformers,
      init = elem
    )
  }

  vapply(text, transform_element, character(1), USE.NAMES = FALSE)
}

convert_local_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\code{\\link{",
      capture(one_or_more(none_of("}["))),
      "}",
      maybe("()"),
      "}"
    ),
    "[\\1()]"
  )
}

convert_special_alien_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\code{\\link[",
      capture(one_or_more(none_of("][:"))),
      ":",
      capture(one_or_more(none_of("]["))),
      "]{",
      maybe(
        capture_group(1),
        "::"
      ),
      capture_group(2),
      maybe("()"),
      "}",
      maybe("()"),
      "}"
    ),
    "[\\1::\\2()]"
  )
}

convert_package_alien_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\code{\\link[",
      capture(one_or_more(none_of("][:"))),
      ":",
      capture(one_or_more(none_of("]["))),
      "]{",
      capture(one_or_more(none_of("}["), type = "lazy")),
      maybe("()"),
      "}",
      capture(zero_or_more(none_of("}["), type = "lazy")),
      maybe("()"),
      "}"
    ),
    "[`\\3\\4()`][\\1::\\2]"
  )
}

convert_alias_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\code{\\link[=",
      capture(one_or_more(none_of("][:"))),
      "]{",
      capture(one_or_more(none_of("}[:"), type = "lazy")),
      or(
        "}",
        "}()",
        "()}"
      ),
      "}"
    ),
    "[`\\2()`][\\1]"
  )
}

convert_alien_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\code{\\link[",
      capture(none_of("="), zero_or_more(none_of("][:"))),
      "]{",
      capture(one_or_more(none_of("}[:"), type = "lazy")),
      or(
        "}",
        "}()",
        "()}"
      ),
      "}"
    ),
    "[\\1::\\2()]"
  )
}

convert_S4_code_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\code{\\linkS4class{",
      capture(one_or_more(none_of("}"))),
      "}}"
    ),
    "[\\1-class]"
  )
}

convert_S4_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\linkS4class{",
      capture(one_or_more(none_of("}"))),
      "}"
    ),
    "[\\1-class]"
  )
}

convert_non_code_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\link{",
      capture(one_or_more(none_of("}[:"))),
      "}"
    ),
    "[\\1]"
  )
}

convert_non_code_special_alien_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\link[",
      capture(one_or_more(none_of("][:"))),
      ":",
      capture(one_or_more(none_of("]["))),
      "]{",
      capture_group(1),
      "::",
      capture_group(2),
      "}"
    ),
    "[\\1::\\2]"
  )
}

convert_non_code_package_alien_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\link[",
      capture(one_or_more(none_of("][:"))),
      ":",
      capture(one_or_more(none_of("]["))),
      "]{",
      capture(one_or_more(none_of("}["))),
      "}"
    ),
    "[\\3][\\1::\\2]"
  )
}

convert_non_code_alias_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\link[=",
      capture(one_or_more(none_of("]["))),
      "]{",
      capture(one_or_more(none_of("}[:"))),
      "}"
    ),
    "[\\2][\\1]"
  )
}

convert_non_code_alien_links <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\link[",
      capture(none_of("="), zero_or_more(none_of("]["))),
      "]{",
      capture(one_or_more(none_of("}[:"))),
      "}"
    ),
    "[\\2][\\1::\\2]"
  )
}

convert_code <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\code{",
      capture(one_or_more(none_of("{}"))),
      "}"
    ),
    "`\\1`"
  )
}

convert_emph <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\emph{",
      capture(one_or_more(none_of("{}"))),
      "}"
    ),
    "*\\1*"
  )
}

convert_bold <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\",
      or("bold", "strong"),
      "{",
      capture(one_or_more(none_of("{}"))),
      "}"
    ),
    "**\\1**"
  )
}

convert_href <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\href{",
      capture(one_or_more(none_of("{}"))),
      "}{",
      capture(one_or_more(none_of("{}"))),
      "}"
    ),
    "[\\2](\\1)"
  )
}

convert_url <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\url{",
      capture(one_or_more(none_of("{}"))),
      "}"
    ),
    "<\\1>"
  )
}

remove_link <- function(text) {
  re_substitutes(
    global = TRUE,
    text,
    rex(
      "\\link{",
      capture(one_or_more(none_of("}"))),
      "}"
    ),
    "\\1"
  )
}

indent_param_return <- function(text) {
  for (i in 1:100) {
    new_text <- re_substitutes(
      global = TRUE,
      text,
      rex(
        capture(
          any_blanks,
          one_or_more("#"),
          "'",
          any_blanks,
          "@",
          or("param", "return"),
          or(
            group(" ", zero_or_more(any)),
            ""
          ),
          newline,
          zero_or_more(
            any_blanks,
            one_or_more("#"),
            "'",
            or(
              group(
                "   ",
                none_of("@"),
                zero_or_more(any)
              ),
              ""
            ),
            newline
          ),
          any_blanks,
          one_or_more("#"),
          "' "
        ),
        capture(none_of("@", " "))
      ),
      "\\1  \\2"
    )

    if (new_text == text) {
      return(text)
    }

    text <- new_text
  }

  # Should never be reached
  return(text)
}
