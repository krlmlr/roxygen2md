test_that("cruise_control() leads through a whole conversion", {
  local_mocked_bindings(has_roxygen2_config = function() TRUE, installed_roxygen2_version = function() "8.0.1")
  document <- function() desc::desc_set("Config/roxygen2/version" = "8.0.1")

  r <- c("#' Use \\code{x} with \\code{\\link{f}}", "#' and \\eqn{y}.", "f <- function() NULL")
  description <- setdiff(package_description(version = "8.0.0"), "Encoding: UTF-8")
  with_package(r = r, description = description, {
    # Together with the encoding, roxygen2 needs it
    step <- get_step(document)
    expect_equal(step$status, "review")
    expect_equal(step$stage, "document")
    expect_equal(step$files, "DESCRIPTION")
    expect_null(step$committed)
    expect_equal(desc::desc_get("Encoding")[[1]], "UTF-8")
    expect_match(step$text, "now declares the encoding", all = FALSE)
    expect_equal(git("rev-list", "--count", "HEAD"), "1")

    step <- get_step()
    expect_equal(step$stage, "none")
    expect_equal(step$committed$stage, "document")
    expect_equal(step$committed$message, "docs: Update the documentation")
    expect_match(step$text[1], "^Committed .*: Update the documentation")
    expect_equal(step$committed$hash, git("rev-parse", "--short", "HEAD"))
    expect_equal(git("log", "-1", "--format=%B")[3], "Roxygen2md-Stage: pkg document")

    step <- get_step()
    expect_equal(step$stage, "simple")
    expect_equal(step$committed$stage, "none")
    expect_equal(step$files, "R/pkg.R")
    expect_match(step$text, "1 line in 1 file$", all = FALSE)
    expect_match(step$text, "The next stage is `full`", all = FALSE)

    # Edits are committed, too
    brio::write_lines("NULL", "R/new.R")
    unlink("man/f.Rd")
    step <- get_step()
    expect_equal(step$stage, "full")
    expect_equal(step$committed$stage, "simple")
    expect_setequal(git("show", "--name-only", "--format=", "HEAD"), c("R/new.R", "R/pkg.R", "man/f.Rd"))
    expect_equal(step$lines$text, "#' Use `x` with [f()]")
    expect_match(step$text, "Nothing is left to convert after that", all = FALSE)

    step <- get_step()
    expect_equal(step$status, "done")
    expect_equal(step$stage, NA_character_)
    expect_equal(step$committed$stage, "full")
    expect_equal(nrow(step$lines), 0)
    expect_match(step$text, "find_rd()", fixed = TRUE, all = FALSE)
    expect_equal(git("status", "--porcelain"), character())

    expect_equal(get_step()$status, "done")
    expect_null(get_step()$committed)
  })
})

test_that("cruise_control() documents the package", {
  with_package(r = c("#' Title", "#'", "#' \\code{x}", "#' @name g", "NULL"), {
    # The documentation is out of date, this does not mix with the conversion
    messages <- capture_messages(step <- cruise_control())
    expect_equal(step$status, "review")
    expect_equal(step$stage, "document")
    expect_setequal(step$files, c("NAMESPACE", "man/g.Rd"))
    expect_no_match(messages, "Writing|Loading|Updating")

    messages <- capture_messages(step <- cruise_control())
    expect_equal(step$stage, "simple")
    expect_equal(step$files, "R/pkg.R")
    expect_match(brio::read_lines("man/g.Rd"), "\\code{x}", fixed = TRUE, all = FALSE)

    # A comment was edited without documenting
    brio::write_lines(sub("Title", "New title", brio::read_lines("R/pkg.R")), "R/pkg.R")
    messages <- capture_messages(step <- cruise_control())
    expect_equal(step$status, "action")
    expect_equal(step$stage, "simple")
    expect_equal(step$files, "man/g.Rd")
    expect_match(messages, "has changed `man/g.Rd`", all = FALSE)
    expect_equal(git("rev-list", "--count", "HEAD"), "2")

    # Fails
    brio::write_lines("stop('Oops')", "R/bad.R")
    expect_error(suppressMessages(cruise_control()), "failed with the uncommitted changes")
    expect_equal(git("rev-list", "--count", "HEAD"), "2")
    unlink("R/bad.R")

    messages <- capture_messages(step <- cruise_control())
    expect_equal(step$status, "done")
    expect_equal(step$committed$stage, "simple")
    expect_match(messages, "Committed .* \"docs: Convert simple Rd markup", all = FALSE)
    expect_equal(git("status", "--porcelain"), character())
  })
})

test_that("cruise_control() does not document again if this was undone", {
  document <- function() brio::write_lines("\\name{new}", "man/f.Rd")
  with_package(r = "#' \\code{x}\nNULL", {
    expect_equal(get_step(document)$stage, "document")
    git("checkout", "--quiet", "--", "man")
    step <- get_step(function() stop("Oops"))
    expect_equal(step$status, "action")
    expect_equal(step$stage, "document")
    expect_match(step$text, "To run it after all: `devtools::document()`", fixed = TRUE, all = FALSE)

    # Other changes are not from this stage
    brio::write_lines("NULL", "R/new.R")
    expect_equal(get_step(document)$status, "action")
    step <- get_step(document)
    expect_null(step$committed)
    expect_match(step$text, "not from a stage", all = FALSE)
    git("stash", "push", "--quiet", "--include-untracked", "--", git_paths())
    expect_equal(get_step(function() stop("Oops"))$stage, "document")

    # Run after all
    document()
    commit_by_hand("document")
    step <- get_step(document)
    expect_equal(step$status, "review")
    expect_equal(step$stage, "simple")
  })

  # Up to date for git
  with_package(r = "#' \\code{x}\nNULL", {
    brio::write_lines("man", ".gitignore")
    git("rm", "--quiet", "-r", "--cached", "man")
    commit_all()
    expect_equal(get_step(document)$stage, "simple")
  })

  # Without git, this would not be recognized
  with_package(git = FALSE, r = "#' \\code{x}\nNULL", {
    expect_equal(get_step(document)$stage, "simple")
  })
})

test_that("cruise_control() shows a way out if the documentation differs on every run", {
  document <- function() cat("% New line\n", file = "man/f.Rd", append = TRUE)
  with_package(r = "#' \\code{x} \\link{y}\nNULL", {
    for (stage in c("document", "simple", "full")) {
      expect_equal(get_step(document)$stage, stage)
      step <- get_step(document)
      expect_equal(step$status, "action")
      expect_match(step$text, paste0("If this happens with each call, commit by hand: ", commit_command(stage)), fixed = TRUE, all = FALSE)
      commit_by_hand(stage)
    }
    expect_equal(get_step(document)$status, "done")
  })
})

test_that("cruise_control() asks to commit changes that are not from a stage", {
  with_package(r = "#' \\code{x}\nNULL", {
    brio::write_lines("Notes", "notes.txt")
    brio::write_lines("#' Title\nNULL", "R/new.R")
    step <- get_step()
    expect_equal(step$status, "action")
    expect_match(step$text, "Uncommitted changes in `R/new.R`", all = FALSE)
    expect_match(step$text, "`git add -- DESCRIPTION R man`, then `git commit -m \"<describe the changes>\" -- DESCRIPTION R man`", fixed = TRUE, all = FALSE)

    # The check runs here, too
    step <- get_step(function() brio::write_lines("\\name{new}", "man/new.Rd"))
    expect_equal(step$status, "action")
    expect_equal(step$files, "man/new.Rd")
    expect_error(get_step(function() stop("Oops")), "failed with the uncommitted changes")
    expect_equal(git("rev-list", "--count", "HEAD"), "1")

    # Not if it would do more than expected
    local_mocked_bindings(compare_roxygen2 = function() 1)
    step <- get_step(function() stop("Oops"))
    expect_equal(step$status, "action")
    expect_match(step$text, "is newer than the version", all = FALSE)
  })
})

test_that("cruise_control() commits generated C++ files with the R files", {
  with_package(r = "#' \\code{x}\nNULL", {
    dir.create("src")
    generated <- c("src/RcppExports.cpp", "src/cpp11.cpp")
    document <- function() for (path in c(generated, "src/other.cpp")) brio::write_lines("// Generated", path)
    step <- get_step(document)
    expect_setequal(step$files, generated)
    expect_match(step$text, "git stash .* src/RcppExports.cpp src/cpp11.cpp`", all = FALSE)

    # Also a part of the check
    expect_equal(get_step(function() brio::write_lines("// New", generated[[1]]))$files, generated[[1]])

    expect_equal(get_step()$committed$stage, "document")
    expect_setequal(git("show", "--name-only", "--format=", "HEAD"), generated)
    expect_equal(get_step()$status, "done")
    expect_equal(git("status", "--porcelain"), "?? src/other.cpp")
  })
})

test_that("cruise_control() names files in src that belong to the generated files", {
  with_package(r = "#' \\code{x}\nNULL", {
    dir.create("src")
    brio::write_lines("// One", "src/code.cpp")
    brio::write_lines("// Generated", "src/cpp11.cpp")
    commit_all()
    get_step()
    brio::write_lines("// Two", "src/code.cpp")
    brio::write_lines("// New", "src/new.cpp")
    for (path in c("src/code.o", "src/pkg.so", "src/pkg.dll")) brio::write_lines("", path)
    brio::write_lines("// Generated again", "src/cpp11.cpp")
    step <- get_step()
    expect_equal(step$committed$stage, "simple")
    expect_match(step$text, "Not committed, .*: `src/code.cpp`, `src/new.cpp`$", all = FALSE)
    expect_setequal(git("show", "--name-only", "--format=", "HEAD"), c("R/pkg.R", "src/cpp11.cpp"))
  })
})

test_that("cruise_control() commits a stage if all files in a path were removed", {
  with_package(r = "#' \\code{x}\nNULL", {
    dir.create("src")
    brio::write_lines("// Generated", "src/cpp11.cpp")
    commit_all()
    get_step()
    git("rm", "--quiet", "src/cpp11.cpp")
    step <- get_step()
    expect_equal(step$status, "done")
    expect_equal(step$committed$stage, "simple")
    expect_setequal(git("show", "--name-only", "--format=", "HEAD"), c("R/pkg.R", "src/cpp11.cpp"))
    expect_equal(git("status", "--porcelain"), character())
  })
})

test_that("cruise_control() does not take back that a file was removed from git", {
  with_package(r = "#' \\code{x}\nNULL", {
    brio::write_lines("NULL", "R/local.R")
    commit_all()
    get_step()
    git("rm", "--quiet", "--cached", "R/local.R")
    for (ignored in c(FALSE, TRUE)) {
      if (ignored) brio::write_lines("R/local.R", ".gitignore")
      step <- get_step()
      expect_equal(step$status, "action")
      expect_match(step$text, "not in the files themselves: `R/local.R`", all = FALSE)
      expect_equal(git("ls-files", "--", "R"), "R/pkg.R")
    }

    # The printed advice: only after the conversion
    expect_match(step$text, "removed only from git: `git reset -- <file>` now, .* after the conversion", all = FALSE)
    git("reset", "--quiet", "--", "R/local.R")
    step <- get_step()
    expect_equal(step$status, "done")
    expect_equal(step$committed$stage, "simple")
    git("rm", "--quiet", "--cached", "R/local.R")
    git("commit", "--quiet", "--message", "Remove")
    expect_equal(get_step()$status, "done")
    expect_equal(git("ls-files", "--", "R"), "R/pkg.R")
  })
})

test_that("git_changed() lists both names of a renamed file", {
  with_package({
    git("config", "diff.renames", "true")
    git("mv", "R/pkg.R", "R/new.R")
    expect_setequal(git_changed(), c("R/pkg.R", "R/new.R"))
  })
})

test_that("cruise_control() leaves other changes alone, also staged ones", {
  with_package(r = "#' \\code{x}\nNULL", {
    brio::write_lines("Other", "other.txt")
    git("add", "other.txt")
    get_step()
    expect_equal(get_step()$status, "done")
    expect_equal(git("status", "--porcelain"), "A  other.txt")
  })
})

test_that("cruise_control() does not lose changes that are only staged", {
  r <- "#' \\code{x}\nNULL"
  with_package(r = r, {
    brio::write_lines(c("# Staged", r), "R/pkg.R")
    git("add", "R")
    brio::write_lines(r, "R/pkg.R")
    step <- get_step(function() stop("Oops"))
    expect_equal(step$status, "action")
    expect_equal(step$stage, NA_character_)
    expect_match(step$text, "not in the files themselves: `R/pkg.R`", all = FALSE)
    expect_equal(git("show", ":R/pkg.R")[1], "# Staged")

    # Drop them
    git("reset", "--quiet", "--", "R/pkg.R")
    expect_equal(get_step()$stage, "simple")

    # Also with a stage that waits, here for a new file
    brio::write_lines("# Staged", "R/new.R")
    git("add", "R")
    unlink("R/new.R")
    step <- get_step()
    expect_equal(step$status, "action")
    expect_equal(step$stage, "simple")
    expect_match(step$text, "not in the files themselves: `R/new.R`", all = FALSE)

    # Keep them
    git("checkout", "--", "R/new.R")
    expect_equal(get_step()$committed$stage, "simple")
    expect_equal(git("show", "HEAD:R/new.R"), "# Staged")
  })
})

test_that("cruise_control() commits files that were edited after `git add`", {
  with_package(r = "#' \\code{x}\nNULL", {
    get_step()
    git("add", "--all")
    brio::write_lines("#' `y`\nNULL", "R/pkg.R")
    step <- get_step()
    expect_equal(step$status, "done")
    expect_equal(step$committed$stage, "simple")
    expect_equal(git("show", "HEAD:R/pkg.R")[1], "#' `y`")
    expect_equal(git("status", "--porcelain"), character())
  })
})

test_that("cruise_control() handles file names that are not in ASCII", {
  skip_if_not(l10n_info()[["UTF-8"]], "The platform cannot represent the file name")
  with_package(r = "NULL", {
    path <- "R/\u00e4 \u4e2d.R"
    brio::write_lines("#' \\code{x}\nNULL", path)
    expect_match(get_step()$text, paste0("Uncommitted changes in `", path, "`"), fixed = TRUE, all = FALSE)
    commit_all()
    expect_equal(get_step()$files, path)
    expect_equal(get_step()$committed$stage, "simple")
    expect_equal(git("ls-tree", "-r", "--name-only", "HEAD", "--", path), path)
    expect_equal(git("status", "--porcelain"), character())
  })
})

test_that("cruise_control() goes on after a commit by hand", {
  with_package(r = "#' \\code{x} \\link{y}\nNULL", {
    get_step()
    commit_all()
    step <- get_step()
    expect_equal(step$stage, "full")
    expect_null(step$committed)

    # The rest is not from the stage any more
    brio::write_lines("NULL", "R/new.R")
    git("add", "R/pkg.R")
    git("commit", "--quiet", "--message", "Only a part")
    step <- get_step()
    expect_equal(step$status, "action")
    expect_match(step$text, "not from a stage", all = FALSE)
  })
})

test_that("cruise_control() goes on after a commit elsewhere, and an amended message", {
  with_package(r = "#' \\code{x}\nNULL", {
    get_step()
    brio::write_lines("Notes", "notes.txt")
    git("add", "notes.txt")
    git("commit", "--quiet", "--message", "Notes")
    git("commit", "--quiet", "--amend", "--message", "Add notes")
    expect_equal(get_step()$committed$stage, "simple")
  })
})

test_that("cruise_control() converts two packages in one repository in turns", {
  with_package(git = FALSE, {
    skip_if(!nzchar(Sys.which("git")), "git is not installed")
    root <- getwd()
    packages <- c("a", "b")
    for (package in packages) {
      dir.create(file.path(package, "R"), recursive = TRUE)
      brio::write_lines(sub("pkg", package, package_description("Roxygen: list(markdown = TRUE)")), file.path(package, "DESCRIPTION"))
      brio::write_lines("#' \\code{x} \\link{y}\nNULL", file.path(package, "R/a.R"))
    }
    git("init", "--quiet")
    commit_all()

    in_turns <- function() {
      steps <- map(packages, function(package) {
        setwd(file.path(root, package))
        get_step()
      })
      setwd(root)
      steps
    }
    expect_equal(map_chr(in_turns(), function(x) x$stage), c("simple", "simple"))
    steps <- in_turns()
    expect_equal(map_chr(steps, function(x) x$stage), c("full", "full"))
    expect_equal(map_chr(steps, function(x) x$committed$stage), c("simple", "simple"))
    expect_equal(map_chr(in_turns(), function(x) x$status), c("done", "done"))
  })
})

test_that("cruise_control() commits a stage if only some of its lines were put back to Rd", {
  with_package(r = c("#' \\code{x}", "#' \\code{y}", "NULL"), {
    step <- get_step()
    expect_match(step$text, "To discard them: .*, and call `cruise_control\\(\\)` right after that", all = FALSE)
    brio::write_lines(c("#' `x`", "#' \\code{y}", "NULL"), "R/pkg.R")
    step <- get_step()
    expect_equal(step$committed$stage, "simple")
    expect_equal(step$status, "action")
    expect_equal(step$lines$line, 2)
    expect_match(step$text, "also converts nested markup and generated files", all = FALSE)
  })
})

test_that("cruise_control() does not repeat a stage that was discarded", {
  r <- "#' \\code{x}\nNULL"
  with_package(r = r, {
    get_step()
    git("checkout", "--quiet", "--", "R")
    step <- get_step()
    expect_equal(step$status, "action")
    expect_equal(step$stage, "simple")
    expect_equal(step$lines$line, 1)
    expect_match(step$text, "`roxygen2md::roxygen2md(\"simple\")`", fixed = TRUE, all = FALSE)

    # Other changes are not from this stage
    brio::write_lines("NULL", "R/new.R")
    expect_match(get_step()$text, "not from a stage", all = FALSE)
    unlink("R/new.R")
    desc::desc_set("Config/roxygen2md/keep" = "simple")
    expect_match(get_step()$text, "not from a stage", all = FALSE)
    git("checkout", "--quiet", "--", "DESCRIPTION")

    # Also if there is less to convert than before
    brio::write_lines("NULL", "R/pkg.R")
    step <- get_step()
    expect_null(step$committed)
    expect_match(step$text, "not from a stage", all = FALSE)

    # Run after all
    brio::write_lines("#' `x`\nNULL", "R/pkg.R")
    commit_by_hand("simple")
    expect_equal(get_step()$status, "done")
  })

  # A new branch is a new start
  with_package(r = r, {
    get_step()
    git("checkout", "--quiet", "--", "R")
    git("checkout", "--quiet", "-b", "other")
    expect_equal(get_step()$status, "review")
  })
})

test_that("cruise_control() can start again on a branch that was created again", {
  with_package(r = "#' \\code{x}\nNULL", {
    main <- git_head()$branch
    git("checkout", "--quiet", "-b", "md")
    get_step()
    expect_equal(get_step()$status, "done")
    git("checkout", "--quiet", main)
    git("branch", "--quiet", "-D", "md")
    git("checkout", "--quiet", "-b", "md")

    step <- get_step()
    expect_equal(step$status, "action")
    expect_match(step$text, "on all branches: `unlink", all = FALSE)
    command <- sub(".*start again.*`(unlink.*)`.*", "\\1", grep("start again", step$text, value = TRUE))
    eval(parse(text = command))
    expect_equal(get_step()$status, "review")
    get_step()

    # The commit counts, too
    git("revert", "--no-edit", "HEAD")
    expect_no_match(get_step()$text, "start again")
  })
})

test_that("cruise_control() does not repeat a stage that was undone after its commit", {
  with_package(r = "#' \\code{x}\nNULL", {
    get_step()
    get_step()
    git("reset", "--quiet", "--hard", "HEAD~")
    expect_equal(get_step()$status, "action")

    git("reset", "--quiet", "--hard", "HEAD@{1}")
    git("revert", "--no-edit", "HEAD")
    expect_equal(get_step()$status, "action")

    # In a clone, only the message of the commit is left
    unlink(log_path())
    step <- get_step()
    expect_equal(step$status, "action")
    expect_equal(step$stage, "simple")

    # Other packages in the same repository don't count
    desc::desc_set("Package" = "pk")
    commit_all()
    expect_equal(get_step()$status, "review")
  })
})

test_that("cruise_control() commits lines that were put back to Rd, and asks about them", {
  with_package(r = c("#' \\code{x} \\link{y}", "#' \\link{z}", "NULL"), {
    expect_equal(get_step()$stage, "simple")
    expect_equal(get_step()$stage, "full")
    brio::write_lines(c("#' \\code{x} [y]", "#' [z]", "NULL"), "R/pkg.R")
    step <- get_step()
    # The simple stage has nothing new to do, except for what a later stage has left behind
    expect_equal(step$status, "action")
    expect_equal(step$stage, "simple")
    expect_equal(step$committed$stage, "full")
    expect_equal(step$lines$line, 1)

    desc::desc_set("Config/roxygen2md/keep" = "simple")
    expect_equal(get_step()$status, "action")
    commit_all()
    expect_equal(get_step()$status, "done")
  })
})

test_that("cruise_control() keeps markup according to DESCRIPTION", {
  r <- c("#' \\code{x}", "#' \\link{z}", "#' \\emph{a", "#' b} \\link{z}", "NULL")
  with_package(git = FALSE, r = r, {
    desc::desc_set("Config/roxygen2md/keep" = "simple")
    step <- get_step()
    expect_equal(step$stage, "full")
    expect_match(step$text, "Change it back where you keep it", all = FALSE)
    expect_equal(brio::read_lines("R/pkg.R"), c("#' \\code{x}", "#' [z]", "#' *a", "#' b* [z]", "NULL"))
    expect_equal(get_step()$status, "done")

    brio::write_lines(r, "R/pkg.R")
    desc::desc_set("Config/roxygen2md/keep" = "full")
    expect_equal(get_step()$status, "done")
  })
})

test_that("cruise_control() does not commit a stage that has failed", {
  # Not for the check if the documentation is up to date
  fail_later <- function() if (!any(grepl("\\", brio::read_lines("R/pkg.R"), fixed = TRUE))) stop("Oops")

  with_package(r = "#' \\code{x}\nNULL", {
    expect_error(get_step(fail_later), "failed half way.*Files that have changed: `R/pkg.R`.*They are not committed")
    step <- get_step()
    expect_equal(step$status, "action")
    expect_match(step$text, "not from a stage", all = FALSE)

    # Starts again
    git("stash", "push", "--quiet", "--include-untracked", "--", git_paths())
    expect_equal(get_step()$status, "review")
  })

  with_package(r = "#' \\code{x} \\link{y}\nNULL", {
    get_step()
    # The stage before is committed
    error <- expect_error(get_step(fail_later), "The stage `full` failed half way")
    expect_match(conditionMessage(error), "They are not committed, also not by the next call")
    expect_equal(git("rev-list", "--count", "HEAD"), "2")
  })

  with_package(r = "#' Title\nNULL", {
    expect_equal(get_step(function() stop("Oops"))$status, "done")
  })
  with_package(r = "#' \\code{x}\nNULL", {
    expect_error(get_step(function() stop("Oops")), "The stage `document` failed half way.*No file has changed")
  })

  with_package(r = "#' \\code{x}\nNULL", {
    # Without an end
    expect_error(get_step(function() brio::write_lines("#' \\code{x}\nNULL", "R/pkg.R")), "failed half way.*No file has changed")
  })
})

test_that("cruise_control() keeps the stage if the commit fails", {
  with_package(r = "#' \\code{x}\nNULL", {
    get_step()
    brio::write_lines("\\name{new}", "man/new.Rd")
    git("config", "user.useConfigOnly", "true")
    with_envvars(c(GIT_AUTHOR_EMAIL = NA, GIT_COMMITTER_EMAIL = NA, EMAIL = NA), {
      error <- expect_error(get_step(), "Could not commit the stage `simple`")
      expect_match(conditionMessage(error), commit_command("simple"), fixed = TRUE)
    })

    # A hook, also one that asks for input
    skip_on_os("windows")
    dir.create(".git/hooks", showWarnings = FALSE)
    brio::write_lines(c("#!/bin/sh", "read x", "echo Hook {fails} >&2", "exit 1"), ".git/hooks/pre-commit")
    Sys.chmod(".git/hooks/pre-commit", "755")
    expect_error(get_step(), "Could not commit the stage `simple`")

    # A hook that changes files
    brio::write_lines(c("#!/bin/sh", "echo NULL > R/hook.R"), ".git/hooks/pre-commit")
    step <- get_step()
    expect_equal(step$status, "action")
    expect_equal(step$committed$stage, "simple")
    expect_match(step$text, "Uncommitted changes in `R/hook.R`", all = FALSE)
  })
})

test_that("cruise_control() keeps what a hook has staged", {
  skip_on_os("windows")
  with_package(r = "#' \\code{x}\nNULL", {
    get_step()
    brio::write_lines("Other", "other.txt")
    git("add", "other.txt")
    dir.create(".git/hooks", showWarnings = FALSE)
    hook <- c("#!/bin/sh", "echo '# Hook' >> R/pkg.R", "echo Hook > '[h]ook.txt'", "git add R/pkg.R '[h]ook.txt'")
    brio::write_lines(hook, ".git/hooks/pre-commit")
    Sys.chmod(".git/hooks/pre-commit", "755")

    expect_equal(get_step()$status, "done")
    expect_equal(git("show", "HEAD:R/pkg.R"), c("#' `x`", "NULL", "# Hook"))
    expect_equal(git("status", "--porcelain"), "A  other.txt")
  })
})

test_that("cruise_control() keeps what a hook has staged outside of the package, or in an ignored path", {
  skip_on_os("windows")
  with_package({
    dir.create("sub/R", recursive = TRUE)
    dir.create("sub/src")
    brio::write_lines(package_description("Roxygen: list(markdown = TRUE)"), "sub/DESCRIPTION")
    brio::write_lines("#' \\code{x}\nNULL", "sub/R/a.R")
    brio::write_lines("// Generated", "sub/src/cpp11.cpp")
    commit_all()
    brio::write_lines("cpp11.cpp", ".gitignore")
    commit_all()
    hook <- c("#!/bin/sh", "echo Hook > hook.txt", "mkdir -p sub/src", "echo Hook > sub/src/cpp11.cpp", "git add --force hook.txt sub/src/cpp11.cpp")

    # with_package() restores the directory
    setwd("sub")
    get_step()
    git("rm", "--quiet", "src/cpp11.cpp")
    dir.create("../.git/hooks", showWarnings = FALSE)
    brio::write_lines(hook, "../.git/hooks/pre-commit")
    Sys.chmod("../.git/hooks/pre-commit", "755")
    expect_equal(get_step()$status, "done")
    expect_equal(git("show", "HEAD:hook.txt"), "Hook")
    expect_equal(git("status", "--porcelain"), character())
  })
})

test_that("cruise_control() needs a branch with a commit, and no merge in progress", {
  with_package(git = FALSE, {
    skip_if(!nzchar(Sys.which("git")), "git is not installed")
    git("init", "--quiet")
    step <- get_step()
    expect_equal(step$status, "action")
    expect_match(step$text, "before the conversion", all = FALSE)

    commit_all()
    writeLines(git_head()$commit, ".git/MERGE_HEAD")
    expect_match(get_step()$text, "Finish or abort", all = FALSE)
    unlink(".git/MERGE_HEAD")

    git("checkout", "--quiet", "--detach")
    expect_match(get_step()$text, "No branch", all = FALSE)
  })
})

test_that("cruise_control() does not run with an older roxygen2", {
  with_package(r = "#' \\code{x}\nNULL", description = package_description(version = "99.0.0"), {
    step <- get_step(function() stop("Oops"))
    expect_equal(step$status, "action")
    expect_match(step$text, "Update roxygen2", all = FALSE)
    expect_equal(git("status", "--porcelain"), character())

    # Also not for the check
    brio::write_lines("NULL", "R/new.R")
    expect_match(get_step(function() stop("Oops"))$text, "Update roxygen2", all = FALSE)
  })
})

test_that("cruise_control() works without git", {
  with_package(git = FALSE, r = "#' \\code{x} and \\link{y}\nNULL", {
    step <- get_step()
    expect_equal(step$status, "review")
    expect_equal(step$stage, "simple")
    expect_match(step$text, "Without git", all = FALSE)
    expect_equal(get_step()$stage, "full")
    expect_equal(get_step()$status, "done")
  })
  with_package(git = FALSE, r = "#' \\code{x}\nNULL", {
    error <- expect_error(get_step(function() stop("Oops")), "failed half way")
    expect_no_match(conditionMessage(error), "git")
  })
})

test_that("cruise_control() ignores a repository that ignores the package", {
  with_package(git = FALSE, r = "#' \\code{x}\nNULL", {
    skip_if(!nzchar(Sys.which("git")), "git is not installed")
    git("init", "--quiet")
    brio::write_lines("*", ".gitignore")
    git("add", "--force", ".gitignore")
    git("commit", "--quiet", "--message", "Ignore")

    expect_match(get_step()$text, "Without git", all = FALSE)
  })
})

test_that("cruise_control() works for a package in a subdirectory, and in a worktree", {
  with_package(git = FALSE, {
    skip_if(!nzchar(Sys.which("git")), "git is not installed")
    dir.create("sub/R", recursive = TRUE)
    brio::write_lines(package_description("Roxygen: list(markdown = TRUE)"), "sub/DESCRIPTION")
    brio::write_lines("#' \\code{x}\nNULL", "sub/R/a.R")
    git("init", "--quiet")
    commit_all()
    git("worktree", "add", "--quiet", "-b", "other", "tree")
    brio::write_lines("# Change", "R/pkg.R")

    # with_package() restores the directory
    root <- getwd()
    setwd("sub")
    expect_equal(get_step()$files, "R/a.R")
    expect_equal(git_changed(), "R/a.R")
    step <- get_step()
    expect_equal(step$status, "done")
    expect_equal(git("show", "--name-only", "--format=", "HEAD"), "sub/R/a.R")

    setwd(file.path(root, "tree/sub"))
    expect_equal(get_step()$status, "review")
    expect_equal(get_step()$committed$stage, "simple")
  })
})

test_that("cruise_control() fails outside of a package", {
  dir <- tempfile()
  dir.create(dir)
  old <- setwd(dir)
  on.exit({
    setwd(old)
    unlink(dir, recursive = TRUE)
  })

  expect_error(cruise_control(), "must be called in the directory of a package")
  writeLines("Title: No package", "DESCRIPTION")
  expect_error(cruise_control(), "must be called in the directory of a package")
})

test_that("code_list() shortens long lists", {
  expect_equal(code_list(c("a", "b", "c"), max = 2), "`a`, `b`, and 1 more")
})

test_that("cruise_control() prints lines as they are, and not too many", {
  with_package(r = c("#' \\code{x}   {.file y} {z} {{a", rep("#' \\code{x}", 50), "NULL"), {
    get_step()
    git("checkout", "--quiet", "--", "R")
    messages <- capture_messages(expect_invisible(cruise_control()))
    expect_match(messages, "R/pkg.R:1: #' \\code{x}   {.file y} {z} {{a", fixed = TRUE)
    expect_match(messages, "More lines, see `lines` in the returned list: R/pkg.R (1)", fixed = TRUE)
  })
})

test_that("cruise_control() lists converted links that need a decision", {
  r <- c("#' \\code{\\link{f}}", "#' \\code{\\link{f}(x)}", "#' \\code{a} \\link{f} \\code{b}", "#' [g()]", "NULL")
  with_package(r = r, {
    get_step()
    step <- get_step()
    expect_equal(step$stage, "full")
    expect_equal(step$lines$text, c("#' [f()]", "#' `[f](x)`"))
  })
})

test_that("cruise_control() does not convert nested markup, and lists it at the end", {
  r <- c("#' \\code{f(\\code{x})} \\code{a}", "#' \\code{b}", "#' \\emph{a \\emph{b", "#' c} d} \\link{y}", "#' \\strong{\\emph{x}}", "NULL")
  with_package(r = r, {
    expect_equal(get_step()$stage, "simple")
    expect_equal(brio::read_lines("R/pkg.R"), c(r[1], "#' `b`", r[3:4], "#' ***x***", "NULL"))
    step <- get_step()
    expect_equal(step$status, "done")
    expect_equal(step$lines$line, c(1, 3, 4))
    expect_match(step$text, "Nested markup was not converted", all = FALSE)

    desc::desc_set("Config/roxygen2md/keep" = "full")
    commit_all()
    expect_equal(nrow(get_step()$lines), 0)
  })
})

test_that("cruise_control() converts what is next to nested markup", {
  r <- c("#' \\code{f(\\code{x})}", "#' \\code{c}", "#' \\code{a} \\link{b}", "NULL")
  with_package(r = r, {
    expect_equal(get_step()$stage, "simple")
    expect_equal(brio::read_lines("R/pkg.R"), c(r[1], "#' `c`", "#' `a` \\link{b}", "NULL"))
    expect_equal(get_step()$stage, "full")
    expect_equal(brio::read_lines("R/pkg.R"), c(r[1], "#' `c`", "#' `a` [b]", "NULL"))
    expect_equal(get_step()$status, "done")
  })
})

test_that("convert_lines() converts markup that spans lines as a whole, or not at all", {
  # Nested, also if the inner markup is on a line of its own
  text <- c("#' \\code{a", "#' \\emph{x}", "#' b} \\code{y}", "#' \\code{c}")
  expect_equal(convert_lines(text, "simple", "R/pkg.R"), c(text[1:3], "#' `c`"))
  expect_equal(which(find_nested(text, "simple", "R/pkg.R")), 1:3)

  # A line in between that does not change, and markup that starts where other markup ends
  text <- c("#' \\emph{a", "#' b", "#' c} \\strong{d", "#' e} \\link{f}", "#' \\emph{g", "#' h}")
  expect_equal(convert_lines(text, "full", "R/pkg.R"), c("#' *a", "#' b", "#' c* **d", "#' e** [f]", text[5:6]))
})

test_that("cruise_control() finishes without markup, and without roxygen2 comments", {
  with_package(r = "#' Some `code`\nNULL", {
    step <- get_step()
    expect_equal(step$status, "done")
    expect_equal(nrow(step$lines), 0)
  })
  with_package(r = "f <- function() NULL", description = package_description(), {
    expect_equal(get_step()$status, "done")
  })
})

test_that("cruise_control() stops if git fails", {
  with_package({
    writeLines("[broken", ".git/config")
    expect_error(cruise_control(), "bad config")
  })
})

test_that("git() returns NULL without a repository or without git", {
  with_package(git = FALSE, {
    skip_if(!nzchar(Sys.which("git")), "git is not installed")
    with_envvars(c(GPG_TTY = "tty", LANGUAGE = NA), {
      expect_null(git("rev-parse", "--git-dir"))
      expect_equal(Sys.getenv("GPG_TTY"), "tty")
      expect_equal(Sys.getenv("LANGUAGE", unset = NA), NA_character_)
    })
    with_envvars(c(PATH = tempfile()), expect_null(git("--version")))
  })
})

test_that("with_package() is independent of the environment", {
  dir <- normalizePath(tempdir())
  vars <- c(
    GIT_DIR = file.path(dir, "elsewhere"),
    GIT_WORK_TREE = dir,
    GIT_INDEX_FILE = file.path(dir, "index"),
    GIT_CONFIG_COUNT = "2",
    GIT_CONFIG_KEY_0 = "commit.gpgSign", GIT_CONFIG_VALUE_0 = "true",
    GIT_CONFIG_KEY_1 = "gpg.program", GIT_CONFIG_VALUE_1 = "none"
  )
  with_envvars(vars, with_package(r = "#' \\code{x}\nNULL", {
    expect_equal(git("rev-parse", "--git-dir"), ".git")
    expect_equal(get_step()$stage, "simple")
    expect_equal(get_step()$status, "done")
  }))
  expect_false(any(file.exists(vars[c("GIT_DIR", "GIT_INDEX_FILE")])))
})

test_that("cruise_control() leaves generated files alone", {
  with_package({
    rcpp <- c("# Generated by using Rcpp::compileAttributes() -> do not edit by hand", "", "#' \\code{x}", "NULL")
    brio::write_lines(rcpp, "R/RcppExports.R")
    brio::write_lines("#' \\code{x}\nNULL", "R/pkg.R")
    commit_all()
    expect_equal(get_step()$files, "R/pkg.R")
    expect_equal(get_step()$status, "done")
  })
})

test_that("cruise_control() declares the encoding, but does not convert files", {
  description <- setdiff(package_description("Roxygen: list(markdown = TRUE)"), "Encoding: UTF-8")
  latin1 <- as.raw(c(0x23, 0x27, 0x20, 0xe4, 0x0a))
  with_package(description = description, r = "#' \\code{x}\nNULL", {
    step <- get_step()
    expect_equal(step$status, "review")
    expect_equal(step$stage, "document")
    expect_equal(desc::desc_get("Encoding")[[1]], "UTF-8")

    git("checkout", "--quiet", "--", "DESCRIPTION")
    expect_match(get_step()$text, "desc_set(\"Encoding\", \"UTF-8\"); devtools::document()", fixed = TRUE, all = FALSE)

    for (path in c("man/f.Rd", "R/pkg.R")) {
      writeBin(latin1, path)
      step <- get_step()
      expect_equal(step$status, "action")
      expect_match(step$text, paste0("Not in UTF-8.*: `", path, "`"), all = FALSE)
      expect_equal(readBin(path, "raw", 10), latin1)
      unlink(path)
    }
  })
})

test_that("cruise_control() explains how to enable Markdown if a field is in the way", {
  local_mocked_bindings(has_roxygen2_config = function() TRUE)

  with_package(description = package_description("Roxygen: list(markdown = FALSE)"), {
    step <- get_step()
    expect_equal(step$status, "action")
    expect_equal(step$stage, "none")
    expect_match(step$text, "Add `Config/roxygen2/markdown: TRUE` to `DESCRIPTION`", all = FALSE)
    expect_match(step$text, "convert nothing: `desc::desc_set(\"Config/roxygen2md/keep\", \"full\")`", fixed = TRUE, all = FALSE)
    expect_equal(git("status", "--porcelain"), character())
  })
})

test_that("cruise_control() asks before it documents again", {
  document <- function() desc::desc_set("Config/roxygen2/version" = "8.0.0")

  for (field in c("RoxygenNote: 7.3.3", "Language: en")) {
    with_package(r = "#' \\code{x}\nNULL", description = c("Package: pkg", "Encoding: UTF-8", field), {
      local_mocked_bindings(installed_roxygen2_version = function() "8.0.0")
      expect_equal(get_step(document)$stage, "document")
      git("checkout", "--quiet", "--", "DESCRIPTION")
      step <- get_step(document)
      expect_equal(step$status, "action")
      expect_equal(nrow(step$lines), 0)
      expect_match(step$text, "`devtools::document()`", fixed = TRUE, all = FALSE)
    })
  }
})

test_that("cruise_control() keeps Windows line endings, and converts lines that are indented with tabs", {
  with_package(r = c("\t#' \\code{x}\r", "\tNULL\r"), {
    # Independent of `native_eol()`
    writeBin(charToRaw("\t#' \\code{x}\r\n\tNULL\r\n"), "R/pkg.R")
    commit_all()
    expect_equal(get_step()$status, "review")
    expect_equal(rawToChar(readBin("R/pkg.R", "raw", 100)), "\t#' `x`\r\n\tNULL\r\n")
    expect_equal(get_step()$status, "done")
  })
})
