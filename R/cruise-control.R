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
#'   This is needed with a newer version of roxygen2, or if the documentation is out of date before the first conversion.
#'   If all files are in UTF-8, this stage also declares the encoding in `DESCRIPTION`.
#'   Files in other encodings are only listed, please convert them by hand.
#' - `"none"`, `"simple"`, `"full"`: Do the same as [roxygen2md()] with this `scope`, except for generated files, such as `R/RcppExports.R`.
#'   Rd markup in roxygen2 comments of C++ files is not converted.
#'
#' You can stop at any time, commit by hand instead, and continue later in a new R session.
#' If the installed roxygen2 is older than the version in `DESCRIPTION`, the function asks you to update it, and does nothing else.
#'
#' Without git, nothing is committed, undone changes are not recognized,
#' and documentation that is out of date is only updated in a stage of its own with a newer version of roxygen2.
#'
#' # What is committed
#'
#' Only changes in `DESCRIPTION`, `NAMESPACE`, `R`, `man`, `src/RcppExports.cpp` and `src/cpp11.cpp` are committed,
#' and only if they are from a stage, including your edits.
#' Other changes in the repository stay as they are, also if they are staged.
#' If there are changes in these paths without a stage, the function asks you to commit them or to set them aside.
#' It also asks if changes are staged, but no longer in the file itself, because a commit would lose them.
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
#'   At the end it is empty, [find_rd()] lists the Rd markup that is left.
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
    return(new_step("done", text = c(
      v = "Done, nothing is left to convert",
      i = "Rd markup that is left does not always need converting, `roxygen2md::find_rd()` lists it."
    )))
  }

  advice <- if (todo$stage == "none") markdown_advice()
  if (!is.null(advice)) {
    return(new_step("action", "none", c(
      "!" = "A field in `DESCRIPTION` is in the way of enabling Markdown",
      ">" = paste0(cli::ansi_strip(advice), ". ", then_next),
      ">" = paste0("Or convert nothing: ", keep_command("full"), ".")
    )))
  }

  step <- NULL
  # Documentation that is out of date must not mix with the first conversion
  if (use_git && todo$stage != "document" && !has_run("none")) {
    first <- list(stage = "document", lines = description_line())
    step <- if (!has_run("document")) {
      run_stage(first, use_git)
    } else if (identical(find_waiting_stage(), "document")) {
      # There are no uncommitted changes, so they were undone
      step_undone(first)
    }
  }

  step %||% if (use_git && has_run(todo$stage)) step_undone(todo) else run_stage(todo, use_git)
}

new_step <- function(status, stage = NA_character_, text, files = character(), lines = empty_lines()) {
  list(status = status, stage = stage, text = text, files = files, lines = lines)
}

# Stages -----------------------------------------------------------------------

stages <- c("document", "none", "simple", "full")

commit_messages <- c(
  document = "docs: Update the documentation",
  none = "docs: Enable Markdown in roxygen2 comments",
  simple = "docs: Convert simple Rd markup to Markdown",
  full = "docs: Convert Rd links to Markdown"
)

# The first stage that is still needed, with the lines to convert, or `NULL`
find_stage <- function() {
  keep <- desc::desc_get("Config/roxygen2md/keep")[[1]]
  has_comments <- nrow(find_lines(find_source_files(), function(text, path) get_roxy_lines(text))) > 0
  if (keep %in% "full" || !has_comments) {
    return(NULL)
  }

  work <- map(set_names(setdiff(stages, if (keep %in% "simple") "simple")), find_work)
  needed <- names(work)[map_int(work, nrow) > 0]
  # Documenting comes first, but only if there is anything else to do
  if (length(setdiff(needed, "document")) > 0) {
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

  tryCatch(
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
    error = function(cnd) {
      files <- find_changed_files(old)
      abort(parent = cnd, call = NULL, message = c(
        paste0("The stage `", stage, "` failed half way."),
        i = if (length(files) == 0) "No file has changed." else paste0("Files that have changed: ", code_list(files), "."),
        if (use_git && length(files) > 0) {
          c(i = "They are not committed, also not by the next call.", ">" = paste0("To start again: ", stash_command(), "."), ">" = paste0("Or finish the stage by hand: run `devtools::document()`, then ", commit_command(stage), "."))
        }
      ))
    }
  )

  if (use_git) {
    if (stage == "document" && length(git_changed()) == 0) {
      return(NULL)
    }
    log_stage(todo)
  }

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
  rest <- if (is.null(following)) "Nothing is left to convert after that." else paste0("The next stage is `", following, "`.")
  new_step("review", stage, files = files, lines = lines, text = c(
    v = title,
    i = paste0("Changed files: ", code_list(files), "."),
    i = if (!is_declared) "`DESCRIPTION` now declares the encoding, all files are in UTF-8.",
    set_names(as.character(review_hints(stage)), "!"),
    format_lines(lines),
    i = if (use_git) {
      paste0("To see the changes: `git diff -w -- ", git_path_list(), "`. To discard them: ", stash_command(), ".")
    } else {
      "Without git, nothing is committed, and lines that you change back to Rd are converted again."
    },
    ">" = paste0(
      "Edit the files where needed, and run `devtools::document()`. ", then_next, " ",
      if (use_git) paste0("It commits all of this to the branch `", git_head()$branch, "`. "), rest
    )
  ))
}

# With `scope = "full"`, simple markup is only converted next to links, for `Config/roxygen2md/keep: simple`
convert_lines <- function(text, scope, path) {
  new_text <- markdownify_roxy_lines(text, scope, path)
  if (scope == "full") {
    links <- new_text != markdownify_roxy_lines(text, "simple", path)
    # Markup that spans lines must be converted as a whole
    spans <- new_text != text
    group <- cumsum(c(TRUE, diff(spans) != 0))[seq_along(text)]
    spans[spans] <- new_text[spans] != markdownify(text[spans], "full")
    keep <- !(links | (spans & group %in% group[links]))
    new_text[keep] <- text[keep]
  }
  new_text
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
      "Check the lines below for links inside backticks, such as `` `f([x])` ``: they show up as plain text. See the messages above for other links that don't work.",
      if (desc::desc_get("Config/roxygen2md/keep") %in% "simple") {
        "Simple markup next to links was converted, too. Change it back where you keep it as Rd."
      },
      paste0(
        "Decide for each link that is now `[x()]`: the help shows parentheses, although the text may not mean a call, for example for a class or a data set. ",
        "To keep the text as it was, use ``[`x`]``, ``[`x`][pkg::x]`` or ``[`x`][y]``."
      )
    )
  )
}

step_undone <- function(todo) {
  stage <- todo$stage
  command <- switch(stage,
    document = paste0(if (!is_encoding_declared()) "desc::desc_set(\"Encoding\", \"UTF-8\"); ", "devtools::document()"),
    paste0("roxygen2md::roxygen2md(\"", stage, "\")")
  )
  lines <- todo$lines[!is.na(todo$lines$line), ]
  new_step("action", stage, lines = lines, text = c(
    "!" = paste0("The stage `", stage, "` has already run, and is needed again"),
    i = "Its changes were undone, or there is something new to do. It does not run a second time without your decision.",
    format_lines(lines),
    ">" = paste0("To run it after all: `", command, "`, then review and commit the changes."),
    ">" = paste0(if (stage == "simple") "To skip it for good: " else "To convert nothing more: ", keep_command(if (stage == "simple") "simple" else "full"), ", then commit `DESCRIPTION`."),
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
  if (!is.null(text)) {
    new_step("action", text = c("!" = text, ">" = then_next))
  }
}

# Returns `NULL` if the changes can be committed for this stage
check_changes <- function(stage) {
  by_hand <- c(
    ">" = paste0("Commit them: ", commit_command(stage), "."),
    ">" = paste0("Or set them aside: ", stash_command(), "."),
    ">" = then_next
  )
  changed <- paste0("Uncommitted changes in ", code_list(git_changed()))

  only_staged <- git_only_staged()
  if (length(only_staged) > 0) {
    return(new_step("action", stage %||% NA_character_, c(
      "!" = paste0("Staged changes that are not in the files themselves: ", code_list(only_staged)),
      i = "The next commit would lose them.",
      ">" = paste0("To put them into the files: `git checkout -- <file>`. To drop them: `git reset -- <file>`. ", then_next)
    )))
  }

  if (compare_roxygen2() == 1) {
    # Documenting is a stage of its own then
    why <- "`devtools::document()` was not run, because the installed roxygen2 is newer than the version in `DESCRIPTION`. Its changes would mix with yours."
    return(new_step("action", stage %||% NA_character_, c("!" = changed, i = why, by_hand)))
  }

  old <- hash_files()
  tryCatch(document_package(), error = function(cnd) {
    abort(parent = cnd, call = NULL, message = c(
      "`devtools::document()` failed with the uncommitted changes.",
      i = "They are not committed. Fix this, and call `cruise_control()` again."
    ))
  })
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
  paths <- git_paths()
  message <- commit_messages[[stage]]
  tryCatch(
    {
      # Only for new files, the commit takes the paths from the working tree, and leaves other staged changes alone
      git("add", "--", paths)
      git("commit", "--quiet", "--message", message, "--message", stage_line(stage), "--", paths)
    },
    error = function(cnd) {
      abort(parent = cnd, call = NULL, message = c(
        paste0("Could not commit the stage `", stage, "`."),
        i = "All changes are still there. Fix the cause, and call `cruise_control()` again.",
        i = paste0("Or set them aside: ", stash_command(), ".")
      ))
    }
  )
  # What a hook has staged is in the commit, but not in the index
  git("reset", "--quiet", "--", paths)

  hash <- git("rev-parse", "--short", "HEAD")
  text <- c(v = paste0("Committed ", hash, " \"", message, "\", to undo: `git revert --no-edit ", hash, "`"))
  list(stage = stage, hash = hash, message = message, text = text)
}

# Stages that have run ---------------------------------------------------------

# A file in the git directory has a line for each stage: what was committed and the branch where it ran, number of lines from `find_work()`, and stage.
log_path <- function() {
  git("rev-parse", "--git-path", paste0("roxygen2md-", desc::desc_get("Package")[[1]]))
}

log_stage <- function(todo) {
  # `cat()` would change the name of a branch in some locales
  old <- map_chr(read_log(), paste, collapse = " ")
  brio::write_lines(c(old, paste(git_tree(), git_head()$branch, nrow(todo$lines), todo$stage)), log_path())
}

read_log <- function() {
  path <- log_path()
  log <- if (file.exists(path)) strsplit(brio::read_lines(path), " ", fixed = TRUE)
  map(log, set_names, c("tree", "branch", "lines", "stage"))
}

# In the message of a commit, for clones and merged branches
stage_line <- function(stage) {
  paste("Roxygen2md-Stage:", desc::desc_get("Package")[[1]], stage)
}

# The stage that the uncommitted changes are from, or `NULL`
find_waiting_stage <- function() {
  log <- read_log()
  last <- if (length(log) > 0) as.list(log[[length(log)]])
  # With as many lines as before, all of it was discarded, and these are other changes
  if (identical(last$tree, git_tree()) && nrow(find_work(last$stage)) < as.integer(last$lines)) last$stage
}

has_run <- function(stage) {
  branch <- git_head()$branch
  logged <- map(read_log(), function(x) if (x[["branch"]] == branch) x[["stage"]])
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

find_source_files <- function() {
  files <- find_r_files()
  files[!is_generated(files)]
}

find_invalid_files <- function() {
  files <- c("DESCRIPTION", find_r_files(), if (!is_encoding_declared()) dir("man", "[.][rR]d$", full.names = TRUE))
  files[!map_lgl(files, function(path) all(validUTF8(readLines(path, warn = FALSE))))]
}

is_encoding_declared <- function() {
  desc::desc_get("Encoding") %in% c("UTF-8", "ASCII")
}

installed_roxygen2_version <- function() getNamespaceVersion("roxygen2")[[1]]

# Is the installed roxygen2 newer (1) or older (-1) than the version that has documented the package?
compare_roxygen2 <- function() {
  # Since roxygen2 8.0.0, the version is in the first of these fields
  fields <- desc::desc_get(c("Config/roxygen2/version", "RoxygenNote"))
  current <- package_version(trimws(fields[!is.na(fields)][1]), strict = FALSE)
  installed <- installed_roxygen2_version()
  if (is.na(current)) 1 else (installed > current) - (installed < current)
}

empty_lines <- function() {
  tibble::tibble(file = character(), line = integer(), text = character())
}

# `fun` takes the lines and the path of a file, and returns a logical vector
find_lines <- function(files, fun) {
  lines <- map(files, function(path) {
    text <- brio::read_lines(path)
    line <- which(fun(text, path))
    tibble::tibble(file = rep(path, length(line)), line = line, text = text[line])
  })
  do.call(rbind, c(list(empty_lines()), lines))
}

is_generated <- function(files) {
  map_lgl(files, function(path) {
    header <- brio::read_lines(path, n = 5)
    any(grepl("^#.*(do not edit by hand|generated by .*compileAttributes)", header, ignore.case = TRUE, useBytes = TRUE))
  })
}

# Text -------------------------------------------------------------------------

then_next <- "Then call `cruise_control()` again."

keep_command <- function(scope) {
  paste0("`desc::desc_set(\"Config/roxygen2md/keep\", \"", scope, "\")`")
}

git_path_list <- function() paste(git_paths(), collapse = " ")

# Without a message, git would open an editor
commit_command <- function(stage) {
  message <- if (is.null(stage)) "<describe the changes>" else c(commit_messages[[stage]], stage_line(stage))
  paste0("`git add -- ", git_path_list(), "`, then `git commit", paste0(" -m \"", message, "\"", collapse = ""), " -- ", git_path_list(), "`")
}

stash_command <- function() {
  paste0("`git stash push --include-untracked -- ", git_path_list(), "`")
}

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
