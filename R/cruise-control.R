#' Convert a package to Markdown, stage by stage
#'
#' @description
#' Call this function again and again in the package directory, until nothing is left to convert.
#' Each call runs one stage of the conversion and `devtools::document()`, and says what to check.
#' Review the changes, and edit the files where needed.
#'
#' **The next call commits the changes to the current branch, with your edits**, and runs the next stage.
#' A branch of its own is a good place for this.
#' The function drives, and you keep your hands on the wheel: the substitutions are not completely safe.
#'
#' @details
#' These are the stages, those that would change nothing are skipped:
#'
#' - `"document"`: Update the documentation, so that these changes don't mix with those from the conversion.
#'   This is needed with a newer version of roxygen2, if the documentation is out of date before the first conversion,
#'   or if `DESCRIPTION` does not declare an encoding. The stage declares UTF-8 then.
#'   Files in other encodings are only listed, please convert them by hand.
#' - `"none"`, `"simple"`, `"full"`: Do the same as [roxygen2md()] with this `scope`, except for generated files, such as `R/RcppExports.R`.
#'   Rd markup in roxygen2 comments of C++ files is not converted, and neither are lines where this would leave markup half converted, such as `\code{f(\code{x})}`.
#'
#' You can stop at any time, commit by hand instead, and continue later in a new R session.
#' If the installed roxygen2 is older than the version in `DESCRIPTION`, the function asks you to update it, and does nothing else.
#'
#' Without git, nothing is committed, and undone changes are not recognized.
#' Documentation that is out of date then has a stage of its own only with a newer version of roxygen2.
#'
#' # What is committed
#'
#' Only changes in `DESCRIPTION`, `NAMESPACE`, `R`, `man`, `src/RcppExports.cpp` and `src/cpp11.cpp` are committed,
#' and only if they are from a stage, including your edits.
#' Other changes in the repository stay as they are, also if they are staged.
#' This includes the source files in `src` that the generated files belong to: the function names them after a commit, please commit them yourself.
#' If there are changes in these paths without a stage, the function asks you to commit them or to set them aside.
#' It also asks if changes are staged, but not in the file itself, because its commit would lose them.
#' This check is per file: if you edit a file after `git add`, only its current content is committed.
#' If you discard a stage, call the function right after that: otherwise, it can commit your next changes as this stage.
#'
#' With uncommitted changes in these paths, each call runs `devtools::document()` first, and expects that this changes no file.
#' Otherwise it stops there, typically because a comment was edited without documenting again.
#' Look at the new changes, and call the function again.
#' If the documentation differs on every run, commit by hand, the function shows the command.
#' If the installed roxygen2 is newer than the version in `DESCRIPTION`, the function neither documents nor commits, and asks you to commit by hand.
#'
#' # Keep Rd markup on purpose
#'
#' A stage runs only once on a branch.
#' If you discard or revert its changes, change lines back to Rd, or add new Rd markup later, the function asks what to do.
#' To convert the lines, call [roxygen2md()].
#' To keep them, add the field `Config/roxygen2md/keep` to `DESCRIPTION`:
#' with the value `simple`, simple markup is only converted next to links, and with the value `full`, nothing is converted.
#'
#' Stages that have run are recognized by a line in the message of their commit, `Roxygen2md-Stage:`, and by a file in the git directory.
#' Keep this line if you squash the commits: without it, the function no longer knows on another branch that the stage has run.
#' The file remembers the name of the branch: if you create a branch again, the function asks, and shows how to delete the file.
#' In another clone, the function may not notice that the stage `"document"` was undone.
#'
#' @return A list, invisibly, with the following elements:
#'
#' - `status`: `"review"` if a stage was run and its changes wait for a review,
#'   `"action"` if you need to decide or to do something before the function can go on,
#'   and `"done"` if nothing is left to convert.
#'   Only repeat the call without a change of your own after `"review"`.
#' - `stage`: The name of the stage that was run or needs an action, or `NA`.
#' - `text`: What the function has printed about the commit and the stage, a character vector.
#' - `files`: The files that this call has changed and not committed.
#' - `lines`: A data frame with columns `file`, `line`, and `text`: the lines that need a decision.
#'   At the end, only lines with nested markup, [find_rd()] lists all Rd markup that is left.
#' - `committed`: `NULL`, or a list with the `stage`, `hash` and `message` of the commit that this call has made.
#'
#' @seealso [roxygen2md()] for the conversion, [find_rd()] for finding remaining Rd markup.
#' @export
#' @examples
#' if (interactive()) {
#'   # Repeat until nothing is left
#'   cruise_control()
#' }
cruise_control <- function() {
  package <- tryCatch(suppressWarnings(read.dcf("DESCRIPTION", "Package")), error = function(e) NA)
  if (length(package) == 0 || is.na(package[1])) {
    cli::cli_abort("{.fn cruise_control} must be called in the directory of a package, {.path {getwd()}} is none.")
  }

  shown <- character()
  withCallingHandlers(
    invisible(with_project(code = cruise_control_local(), quiet = TRUE)),
    # Keeps the messages from roxygen2 that matter, documenting twice in a call repeats them
    message = function(cnd) {
      text <- cli::ansi_strip(conditionMessage(cnd))
      if (text %in% shown || grepl("^(Writing|. (Updating|Loading)) ", text)) {
        tryInvokeRestart("muffleMessage")
      }
      shown <<- c(shown, text)
    }
  )
}

cruise_control_local <- function() {
  # A package in a directory that the repository ignores is not under version control
  use_git <- length(git("ls-files", "--cached", "--others", "--exclude-standard", "--", "DESCRIPTION")) > 0
  committed <- NULL
  step <- check_package(use_git)
  if (is.null(step) && use_git && length(git_changed()) > 0) {
    stage <- find_waiting_stage()
    step <- check_changes(stage)
    if (is.null(step)) {
      committed <- commit_stage(stage)
      # At once, the next stage can fail
      inform(committed$text)
      # A hook can change files
      step <- if (length(git_changed()) > 0) check_changes(NULL)
    }
  }
  step <- step %||% next_stage(use_git)
  inform(step$text)

  step["committed"] <- list(committed[c("stage", "hash", "message")])
  step$text <- c(committed$text, step$text)
  step
}

next_stage <- function(use_git) {
  todo <- find_stage()
  if (is.null(todo)) {
    keep <- desc::desc_get("Config/roxygen2md/keep")
    lines <- find_lines(if (is.na(keep)) find_source_files(), function(text, path) find_nested(text, "full", path))
    return(new_step("done", lines = lines, text = c(
      v = "Done, nothing is left to convert",
      "!" = if (nrow(lines) > 0) "Nested markup was not converted, edit these lines by hand, or leave them:",
      format_lines(lines),
      i = "Rd markup that is left does not always need converting, `roxygen2md::find_rd()` lists it."
    )))
  }

  advice <- if (todo$stage == "none") markdown_advice()
  if (!is.null(advice)) {
    return(new_step("action", "none", c(
      "!" = "A field in `DESCRIPTION` is in the way of enabling Markdown",
      ">" = paste0(gsub("'(DESCRIPTION|Roxygen|Config/roxygen2/markdown)'", "`\\1`", cli::ansi_strip(advice)), ". ", then_next),
      ">" = paste0("Or convert nothing: ", keep_command("full"), ".")
    )))
  }

  step <- NULL
  # Documentation that is out of date must not mix with the first conversion
  if (use_git && todo$stage != "document" && !has_run("none")) {
    first <- list(stage = "document", lines = description_line())
    step <- if (!has_run("document")) {
      run_stage(first, use_git)
    } else if (identical(read_last()$stage, "document")) {
      # Nothing was committed since then, and there are no uncommitted changes
      step_undone(first)
    }
  }

  step %||% if (use_git && has_run(todo$stage)) step_undone(todo) else run_stage(todo, use_git)
}

new_step <- function(status, stage = NA_character_, text, files = character(), lines = empty_lines()) {
  list(status = status, stage = stage, text = text, files = files, lines = lines)
}

# Stages -----------------------------------------------------------------------

commit_messages <- c(
  document = "docs: Update the documentation",
  none = "docs: Enable Markdown in roxygen2 comments",
  simple = "docs: Convert simple Rd markup to Markdown",
  full = "docs: Convert Rd links to Markdown"
)
stages <- names(commit_messages)

# The first stage that is still needed, with the lines to convert, or `NULL`
find_stage <- function() {
  keep <- desc::desc_get("Config/roxygen2md/keep")[[1]]
  has_comments <- nrow(find_lines(find_source_files(), function(text, path) get_roxy_lines(text))) > 0
  work <- map(set_names(setdiff(stages, if (keep %in% "simple") "simple")), find_work)
  needed <- names(work)[map_int(work, nrow) > 0]
  # Documenting comes first, but only if there is anything else to do
  if (!(keep %in% "full") && has_comments && length(setdiff(needed, "document")) > 0) {
    list(stage = needed[1], lines = work[[needed[1]]])
  }
}

# The lines that a stage converts
find_work <- function(stage) {
  switch(stage,
    # roxygen2 needs the encoding
    document = description_line(compare_roxygen2() == 1 || !is_encoding_declared()),
    none = description_line(!is_roxygen_field_markdown()),
    # The conversion itself warns, too
    suppressWarnings(find_lines(find_source_files(), function(text, path) text != convert_lines(text, stage, path)))
  )
}

# Stands for the work of the stages that don't convert lines
description_line <- function(is_needed = TRUE) {
  tibble::tibble(file = "DESCRIPTION", line = NA_integer_, text = "")[is_needed, ]
}

# Returns `NULL` if the documentation was up to date
run_stage <- function(todo, use_git) {
  stage <- todo$stage
  old <- hash_files()
  is_declared <- is_encoding_declared()

  explain_error(
    {
      if (!is_declared) {
        desc::desc_set("Encoding", "UTF-8")
      } else if (stage == "none") {
        add_roxygen_field()
      } else if (stage %in% c("simple", "full")) {
        transform_lines(unique(todo$lines$file), function(text, path) convert_lines(text, stage, path), verbose = FALSE)
      }
      document_package()

      following <- find_stage()$stage
      if (identical(following, stage)) {
        cli::cli_abort("The stage {.val {stage}} is still needed after it was run.")
      }
    },
    {
      files <- find_changed_files(old)
      c(
        paste0("The stage `", stage, "` failed half way."),
        i = if (length(files) == 0) "No file has changed." else paste0("Files that have changed: ", code_list(files), "."),
        if (use_git && length(files) > 0) {
          c(i = "They are not committed, also not by the next call.", ">" = paste0("To start again: ", stash_command(), "."), ">" = paste0("Or finish the stage by hand: run `devtools::document()`, then ", commit_command(stage), "."))
        }
      )
    }
  )

  if (use_git && stage == "document" && length(git_changed()) == 0) return(NULL)
  if (use_git) log_stage(stage, nrow(todo$lines))

  files <- find_changed_files(old)
  lines <- find_lines(if (stage == "full") unique(todo$lines$file), function(text, path) {
    seq_along(text) %in% todo$lines$line[todo$lines$file == path] & needs_decision(text)
  })
  count <- cli::pluralize("{nrow(todo$lines)} line{?s} in {length(unique(todo$lines$file))} file{?s}")
  title <- switch(stage,
    document = paste0("Updated the documentation with roxygen2 ", installed_roxygen2_version()),
    none = "Enabled Markdown in `DESCRIPTION`",
    simple = paste0("Converted simple markup, such as `\\code{}` and `\\emph{}`: ", count),
    full = paste0("Converted links: ", count)
  )
  rest <- paste0(
    if (use_git) paste0("It commits all of this to the branch `", git_head()$branch, "`. "),
    if (is.null(following)) "Nothing is left to convert after that." else paste0("The next stage is `", following, "`.")
  )
  new_step("review", stage, files = files, lines = lines, text = c(
    v = title,
    i = paste0("Changed files: ", code_list(files), "."),
    i = if (!is_declared) "`DESCRIPTION` now declares the encoding, all files are in UTF-8.",
    set_names(as.character(review_hints(stage)), "!"),
    format_lines(lines),
    i = if (use_git) {
      paste0("To see the changes: `git status`, and `git diff -w -- ", git_path_list(), "`. To discard them: ", stash_command(), ", and call `cruise_control()` right after that, before any other change.")
    } else {
      "Without git, nothing is committed, and lines that you change back to Rd are converted again."
    },
    ">" = paste("Edit the files where needed, and run `devtools::document()`.", then_next, rest)
  ))
}

# With `scope = "full"`, simple markup is only converted next to links, for `Config/roxygen2md/keep: simple`
convert_lines <- function(text, scope, path) {
  new_text <- markdownify_roxy_lines(text, scope, path)
  skip <- find_nested(text, scope, path, new_text)
  if (scope == "full") {
    skip <- skip | !widen(new_text != markdownify_roxy_lines(text, "simple", path), text, new_text, scope)
  }
  new_text[skip] <- text[skip]
  new_text
}

# Markup that one pass leaves half converted, another pass would be wrong, for example with backticks in backticks
find_nested <- function(text, scope, path, new_text = suppressWarnings(markdownify_roxy_lines(text, scope, path))) {
  again <- suppressWarnings(markdownify_roxy_lines(new_text, scope, path))
  widen(widen(again != new_text, new_text, again, scope), text, new_text, scope)
}

# Markup that spans lines must be converted as a whole, or not at all
widen <- function(lines, text, new_text, scope) {
  # Without pairs of braces, a brace is left where such markup starts
  open <- grepl("{", gsub("\\{(?:[^{}]++|(?R))*\\}", "", text, perl = TRUE), fixed = TRUE)
  is_roxy <- c(get_roxy_lines(text), FALSE)
  end <- 0
  for (start in if (any(lines)) which(open & text != new_text)) {
    if (start <= end) next
    end <- start
    # Up to the line where the conversion doesn't depend on the lines below
    while (is_roxy[end + 1] && markdownify(paste(text[start:end], collapse = "\n"), scope) != paste(new_text[start:end], collapse = "\n")) {
      end <- end + 1
    }
    lines[start:end] <- any(lines[start:end])
  }
  lines
}

# Links that may not mean a call, and brackets in code
needs_decision <- function(text) {
  code <- regmatches(text, gregexpr("`[^`]+`", text))
  grepl("\\[`?[^][`]+\\(\\)`?\\]", text) | map_lgl(code, function(x) any(grepl("\\[.+\\]", x)))
}

# What to look for in the changes
review_hints <- function(stage) {
  switch(stage,
    document = "Check that no text or topic got lost.",
    none = c(
      "Check that the changes in `man` are whitespace only, or intended. Markdown now interprets `_`, `*`, backticks, `[]` and `<>`.",
      "Where this is not intended, put code in backticks, or escape the character with a backslash."
    ),
    simple = "Check that only very few files in `man` have changed, and that no backticks show up there, for example inside other Rd markup.",
    full = c(
      "Check the lines below for links inside backticks, such as `` `f([x])` ``: they show up as plain text. If messages above name other links that don't work, correct them.",
      if (desc::desc_get("Config/roxygen2md/keep") %in% "simple") {
        "Simple markup next to links was converted, too. Change it back where you keep it as Rd."
      },
      "Decide for each link that is now `[x()]`: the help shows parentheses, although the text may not mean a call, for example for a class or a data set.",
      "To keep the text of a link as it was, use ``[`x`]``, ``[`x`][pkg::x]`` or ``[`x`][y]``."
    )
  )
}

step_undone <- function(todo) {
  stage <- todo$stage
  command <- if (stage != "document") paste0("roxygen2md::roxygen2md(\"", stage, "\")") else "devtools::document()"
  lines <- todo$lines[!is.na(todo$lines$line), ]
  # Later changes are not from this stage
  log_stage(stage, 0)
  new_step("action", stage, lines = lines, text = c(
    "!" = paste0("The stage `", stage, "` has already run, and is needed again"),
    i = "Its changes were undone, or there is something new to do. It does not run a second time without your decision.",
    format_lines(lines),
    ">" = paste0(
      "To run it after all: `", if (!is_encoding_declared()) "desc::desc_set(\"Encoding\", \"UTF-8\"); ", command, "`. ",
      if (stage %in% c("simple", "full")) "This also converts nested markup and generated files, change these back. ",
      "Review the changes, and commit them: ", commit_command(stage), "."
    ),
    ">" = paste0(if (stage == "simple") "To skip it for good: " else "To convert nothing more: ", keep_command(if (stage == "simple") "simple" else "full"), ", then commit `DESCRIPTION`."),
    ">" = if (!has_run(stage, log = NULL)) paste0("To start again, forget the stages that have run, on all branches: `unlink(\"", log_path(), "\")`."),
    ">" = then_next
  ))
}

# Uncommitted changes ----------------------------------------------------------

check_package <- function(use_git) {
  invalid <- find_invalid_files()
  head <- if (use_git) git_head()
  text <- if (length(invalid) > 0) {
    paste0("Not in UTF-8, find out the encoding of each file, and convert only these by hand: ", code_list(invalid))
  } else if (compare_roxygen2() == -1) {
    paste0("Update roxygen2, version ", installed_roxygen2_version(), " is older than the version in `DESCRIPTION` and would downgrade the documentation")
  } else if (!use_git) {
    NULL
  } else if (git_is_busy()) {
    "Finish or abort the merge, rebase, or similar operation in this repository first"
  } else if (head$commit == "(initial)") {
    "Commit the package before the conversion"
  } else if (head$branch == "(detached)") {
    "No branch is checked out, create or switch to one first"
  }
  if (!is.null(text)) new_step("action", text = c("!" = text, ">" = then_next))
}

# Returns `NULL` if the changes can be committed for this stage
check_changes <- function(stage) {
  by_hand <- c(
    ">" = paste0("Commit them: ", commit_command(stage), "."),
    ">" = paste0("Or set them aside: ", stash_command(), ". ", then_next)
  )
  changed <- paste0("Uncommitted changes in ", code_list(git_changed()))

  only_staged <- git_only_staged()
  if (length(only_staged) > 0) {
    return(new_step("action", stage %||% NA_character_, c(
      "!" = paste0("Staged changes that are not in the files themselves: ", code_list(only_staged)),
      i = "`cruise_control()` commits the files as they are, and would lose these changes.",
      ">" = "If the content of a file was staged: `git checkout -- <file>` puts it into the file, `git reset -- <file>` drops it.",
      ">" = paste0("If a file was removed only from git: `git reset -- <file>` now, and remove it from git after the conversion. ", then_next)
    )))
  }

  if (compare_roxygen2() == 1) {
    # Documenting is a stage of its own then
    why <- "`devtools::document()` was not run, because the installed roxygen2 is newer than the version in `DESCRIPTION`. Its changes would mix with yours."
    return(new_step("action", stage %||% NA_character_, c("!" = changed, i = why, by_hand)))
  }

  old <- hash_files()
  why <- "They are not committed. Fix this, and call `cruise_control()` again."
  explain_error(document_package(), c("`devtools::document()` failed with the uncommitted changes.", i = why))
  files <- find_changed_files(old)

  if (length(files) > 0) {
    new_step("action", stage %||% NA_character_, files = files, text = c(
      "!" = paste0("`devtools::document()` has changed ", code_list(files)),
      i = "Typically, a comment was edited without documenting again. The changes are not committed.",
      ">" = paste0("Look at these changes. ", then_next),
      ">" = paste0("If this happens with each call, commit by hand: ", commit_command(stage), ". ", then_next)
    ))
  } else if (is.null(stage)) {
    new_step("action", text = c("!" = changed, i = "They are not from a stage that waits for a commit.", by_hand))
  }
}

commit_stage <- function(stage) {
  message <- commit_messages[[stage]]
  staged <- git_staged()
  explain_error(
    {
      # Only for new files, the commit takes the paths from the working tree, and leaves other staged changes alone
      git("add", "--", git_paths())
      git("commit", "--quiet", "--message", message, "--message", stage_line(stage), "--", git_paths("--with-tree=HEAD"))
    },
    c(
      paste0("Could not commit the stage `", stage, "`."),
      i = "All changes are still there. Fix the cause, and call `cruise_control()` again.",
      i = paste0("Or commit them by hand: ", commit_command(stage), "."),
      i = paste0("Or set them aside: ", stash_command(), ".")
    )
  )
  # What a hook has staged is in the commit, but not in the index
  git("reset", "--quiet", "--", stage_paths)
  hooked <- setdiff(git_staged(), staged)
  if (length(hooked) > 0) git("reset", "--quiet", "--", paste0(":(top,literal)", hooked))

  hash <- git("rev-parse", "--short", "HEAD")
  sources <- grep("[.](o|so|dll)$", setdiff(git_changed("src"), stage_paths), invert = TRUE, value = TRUE)
  text <- c(
    v = paste0("Committed ", hash, " \"", message, "\", to undo: `git revert --no-edit ", hash, "`"),
    "!" = if (length(sources) > 0) paste0("Not committed, please commit these files yourself: ", code_list(sources))
  )
  list(stage = stage, hash = hash, message = message, text = text)
}

# Stages that have run ---------------------------------------------------------

# A file in the git directory has a line for each stage: what was committed and the branch where it ran,
# number of lines from `find_work()` or 0 if it was undone, and stage.
log_path <- function() git("rev-parse", "--git-path", paste0("roxygen2md-", desc::desc_get("Package")[[1]]))

log_stage <- function(stage, lines) {
  # `cat()` would change the name of a branch in some locales
  old <- map_chr(read_log(), paste, collapse = " ")
  brio::write_lines(c(old, paste(git_tree(), git_head()$branch, lines, stage)), log_path())
}

read_log <- function() {
  path <- log_path()
  log <- if (file.exists(path)) strsplit(brio::read_lines(path), " ", fixed = TRUE)
  map(log, set_names, c("tree", "branch", "lines", "stage"))
}

# In the message of a commit, for clones and merged branches
stage_line <- function(stage) paste("Roxygen2md-Stage:", desc::desc_get("Package")[[1]], stage)

# The last stage, if nothing was committed since then
read_last <- function() {
  log <- read_log()
  last <- if (length(log) > 0) as.list(log[[length(log)]])
  if (identical(last$tree, git_tree())) last
}

# The stage that the uncommitted changes are from, or `NULL`
find_waiting_stage <- function() {
  last <- read_last()
  # With as many lines as before, all of it was discarded, and these are other changes
  if (!is.null(last) && nrow(find_work(last$stage)) < as.integer(last$lines)) last$stage
}

has_run <- function(stage, log = read_log()) {
  logged <- map(log, function(x, branch) if (x[["branch"]] == branch) x[["stage"]], git_head()$branch)
  start <- stage_line(NULL)
  message <- trimws(git("rev-list", "--format=%B", paste0("--grep=", start), "HEAD"))
  committed <- substring(message[startsWith(message, start)], nchar(start) + 1)

  # The conversions build on each other
  later <- if (stage == "document") stage else stages[seq(match(stage, stages), length(stages))]
  any(later %in% c(unlist(logged), committed))
}

# Package ----------------------------------------------------------------------

document_package <- function() devtools::document(proj_get())

# The contents of all files that a stage can change
hash_files <- function() {
  files <- c(stage_paths, dir(stage_paths, recursive = TRUE, full.names = TRUE))
  files <- files[file.exists(files) & !dir.exists(files)]
  set_names(hash_file(files), files)
}

find_changed_files <- function(old) {
  new <- hash_files()
  files <- union(names(old), names(new))
  files[!(paste(files, old[files]) == paste(files, new[files]))]
}

find_source_files <- function() Filter(function(path) !is_generated(path), find_r_files())

find_invalid_files <- function() {
  files <- c("DESCRIPTION", find_r_files(), if (!is_encoding_declared()) dir("man", "[.][rR]d$", full.names = TRUE))
  files[!map_lgl(files, function(path) all(validUTF8(readLines(path, warn = FALSE))))]
}

is_encoding_declared <- function() desc::desc_get("Encoding") %in% c("UTF-8", "ASCII")

installed_roxygen2_version <- function() getNamespaceVersion("roxygen2")[[1]]

# Is the installed roxygen2 newer (1) or older (-1) than the version that has documented the package?
compare_roxygen2 <- function() {
  # Since roxygen2 8.0.0, the version is in the first of these fields
  fields <- desc::desc_get(c("Config/roxygen2/version", "RoxygenNote"))
  current <- package_version(trimws(fields[!is.na(fields)][1]), strict = FALSE)
  installed <- installed_roxygen2_version()
  if (is.na(current)) 1 else (installed > current) - (installed < current)
}

empty_lines <- function() tibble::tibble(file = character(), line = integer(), text = character())

# `fun` takes the lines and the path of a file, and returns a logical vector
find_lines <- function(files, fun) {
  lines <- map(files, function(path) {
    text <- brio::read_lines(path)
    line <- which(fun(text, path))
    tibble::tibble(file = rep(path, length(line)), line = line, text = text[line])
  })
  do.call(rbind, c(list(empty_lines()), lines))
}

is_generated <- function(path) {
  header <- brio::read_lines(path, n = 5)
  any(grepl("^#.*(do not edit by hand|generated by .*compileAttributes)", header, ignore.case = TRUE, useBytes = TRUE))
}

# Evaluates `message` only after an error
explain_error <- function(code, message) tryCatch(code, error = function(cnd) abort(message, parent = cnd, call = NULL))

# Text -------------------------------------------------------------------------

then_next <- "Then call `cruise_control()` again."

keep_command <- function(scope) paste0("`desc::desc_set(\"Config/roxygen2md/keep\", \"", scope, "\")`")

git_path_list <- function(...) paste(git_paths(...), collapse = " ")

# Without a message, git would open an editor
commit_command <- function(stage) {
  message <- if (is.null(stage)) "<describe the changes>" else c(commit_messages[[stage]], stage_line(stage))
  message <- paste0(" -m \"", message, "\"", collapse = "")
  paste0("`git add -- ", git_path_list(), "`, then `git commit", message, " -- ", git_path_list("--with-tree=HEAD"), "`")
}

stash_command <- function() paste0("`git stash push --include-untracked -- ", git_path_list(), "`")

format_lines <- function(lines, max = 50) {
  text <- paste0(lines$file, ":", lines$line, ": ", lines$text, recycle0 = TRUE)
  if (length(text) > max) {
    more <- table(lines$file[-seq_len(max)])
    text <- c(text[seq_len(max)], paste0("More lines, see `lines` in the returned list: ", paste0(names(more), " (", more, ")", collapse = ", ")))
  }
  set_names(text, rep(" ", length(text)))
}

code_list <- function(x, max = 10) {
  out <- paste0("`", x[seq_len(min(length(x), max))], "`", collapse = ", ")
  if (length(x) > max) paste0(out, ", and ", length(x) - max, " more") else out
}
