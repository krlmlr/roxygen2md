# Runs git in the current directory and returns the lines of the output,
# or `NULL` without git or a repository. Stops for any other error.
git <- function(...) {
  if (!nzchar(Sys.which("git"))) {
    return(NULL)
  }

  # The message is needed in English, in the encoding of the session.
  # Signing a commit must not ask for a passphrase in the terminal.
  vars <- c(LANGUAGE = "en", GPG_TTY = "")
  stderr <- tempfile("git")
  on.exit(unlink(stderr))
  args <- c("-c", "core.quotepath=off", ...)
  out <- with_envvars(vars, suppressWarnings(system2("git", shQuote(args), stdout = TRUE, stderr = stderr)))
  if (!is.null(attr(out, "status"))) {
    message <- readLines(stderr, warn = FALSE)
    if (any(grepl("not a git repository", message, fixed = TRUE))) {
      return(NULL)
    }
    command <- paste(c("git", ...), collapse = " ")
    abort(c(paste0("`", command, "` failed."), set_names(message, rep("x", length(message)))))
  }

  # brio drops Windows line endings, too
  out <- sub("\r$", "", out, useBytes = TRUE)
  Encoding(out) <- "UTF-8"
  out
}

# The commit and the branch that are checked out, `"(initial)"` and `"(detached)"` without one
git_head <- function() {
  status <- git("status", "--porcelain=v2", "--branch", "--untracked-files=no")
  get <- function(field) sub(field, "", grep(field, status, value = TRUE))
  list(commit = get("^# branch.oid "), branch = get("^# branch.head "))
}

# Is a merge, rebase, or similar in progress?
git_is_busy <- function() {
  files <- c("MERGE_HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD", "BISECT_LOG", "rebase-merge", "rebase-apply")
  any(file.exists(git("rev-parse", rbind("--git-path", files))))
}

# The paths that a stage changes, directly or through `devtools::document()`, which also generates the last two
stage_paths <- c("DESCRIPTION", "NAMESPACE", "R", "man", "src/RcppExports.cpp", "src/cpp11.cpp")

# Those that have files that git doesn't ignore
git_paths <- function() {
  stage_paths[map_lgl(stage_paths, function(path) length(git("ls-files", "--cached", "--others", "--exclude-standard", "--", path)) > 0)]
}

# What is committed in these paths, commits elsewhere don't change this
git_tree <- function() hash(git("ls-tree", "HEAD", "--", stage_paths))

# Files with uncommitted changes, relative to the package
git_changed <- function() {
  unique(c(git_diff(), git_diff("--cached"), git("ls-files", "--others", "--exclude-standard", "--", git_paths())))
}

# Files that are as in the last commit or gone, with something else in the index.
# If a file has changes of its own, it was edited after `git add`, and the index has only an earlier version.
git_only_staged <- function() setdiff(git_diff("--cached"), git_diff())

git_diff <- function(...) {
  git("diff", "--name-only", "--no-renames", "--no-ext-diff", "--relative", ..., "HEAD", "--", git_paths())
}

# Evaluates `code` with these environment variables, `NA` unsets a variable
with_envvars <- function(vars, code) {
  old <- Sys.getenv(names(vars), unset = NA, names = TRUE)
  set <- function(vars) {
    Sys.unsetenv(names(vars)[is.na(vars)])
    vars <- vars[!is.na(vars)]
    if (length(vars) > 0) {
      do.call(Sys.setenv, as.list(vars))
    }
  }
  on.exit(set(old))
  set(vars)
  force(code)
}
