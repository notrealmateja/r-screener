# The nightly threw a full day of data away because `git push` has no retry.
#
# Run 288 on 2026-11-30: every step passed, the pipeline produced commit
# 62f78a0 with 42 files of fresh data, and the push was rejected as a
# non-fast-forward because main had moved during the ~21 minutes the pipeline
# was running. The commit died with the runner. Nothing was wrong with the
# data, the code or the credentials.
#
# That is not an exceptional condition. The pipeline window is 21 minutes wide
# and the step runs last, so ANY push to main while the nightly is working --
# a code commit, another dispatch of this same workflow -- discards the night.
# The step already reasoned about push failure, but only about not SILENCING it
# ("Not || true"), never about recovering from it.
#
# These tests EXECUTE the step's own bash against reproduced races in scratch
# repositories rather than reading it for the word "rebase". A text match would
# pass on a retry loop that pushed nothing, which is how the first draft of
# this fix passed: `git push 2>&1 | tee` makes the pipeline exit status tee's,
# so the rejection read as success and the loop never rebased.

wf_file <- repo_path(".github", "workflows", "daily-update.yml")

`%||%` <- function(a, b) if (is.null(a)) b else a

# The step's run block, taken by boundary rather than through a YAML parser so
# this file adds nothing to the CI package set. Extraction by text can silently
# return a FRAGMENT, and the executions below would then run that fragment and
# report a pass, so the result is asserted instead of trusted: the step must be
# found exactly once, the block must open with a `run: |`, and the dedented
# body must begin and end on the lines named below. Checked byte-for-byte
# against a real YAML parser when it was written.
FIRST_LINE <- 'git config --local user.email "action@github.com"'
LAST_LINE  <- "fi"

commit_step_run <- function() {
  lines <- readLines(wf_file, warn = FALSE)
  at <- grep("^\\s*- name:\\s*Clean stale files and commit updated data\\s*$",
             lines)
  # Absence of the SUBJECT is a failure, never a skip. A locator that returns
  # nothing looks exactly like a clean run otherwise.
  expect_length(at, 1L)

  nxt <- function(from) {
    k <- from
    while (k <= length(lines) && !grepl("^\\s*- name:", lines[k])) k <- k + 1L
    k
  }
  stop_at <- nxt(at[1] + 1L)
  run_at <- grep("^\\s*run:\\s*\\|\\s*$", lines[(at[1] + 1L):(stop_at - 1L)])
  expect_length(run_at, 1L)
  run_at <- at[1] + run_at[1]

  body <- lines[(run_at + 1L):(stop_at - 1L)]
  while (length(body) && !nzchar(trimws(body[length(body)])))
    body <- body[-length(body)]
  expect_gt(length(body), 20L)

  # A block scalar is dedented by the indent of its first non-empty line; lines
  # indented further keep the difference, which is what the loops below rely on.
  nonblank <- body[nzchar(trimws(body))]
  indent <- nchar(sub("^( *).*$", "\\1", nonblank[1]))
  expect_gt(indent, 0L)
  body <- sub(sprintf("^ {0,%d}", indent), "", body)

  expect_equal(body[1], FIRST_LINE)
  expect_equal(body[length(body)], LAST_LINE)
  paste(body, collapse = "\n")
}

have_tools <- function() {
  nzchar(Sys.which("git")) && nzchar(Sys.which("bash")) &&
    nzchar(Sys.which("python3"))
}

# A bare origin plus two clones of it: `runner` stands in for the nightly,
# `other` for whatever else pushes to main. HOME is redirected so the developer
# global config -- commit signing, pull.rebase, hooks -- cannot decide the
# outcome, and the branch is created by explicit refspec so the git default
# branch name cannot either.
scratch_remote <- function() {
  root <- file.path(tempdir(), paste0("pushrace-", as.integer(Sys.time()),
                                     "-", sample.int(1e6, 1)))
  dir.create(root, recursive = TRUE)
  home <- file.path(root, "home"); dir.create(home)
  env <- c(paste0("HOME=", home), "GIT_CONFIG_NOSYSTEM=1",
           "GIT_TERMINAL_PROMPT=0", "GIT_ALLOW_PROTOCOL=file")
  sh <- function(cmd, dir = root) {
    out <- suppressWarnings(system2("bash", c("-c", shQuote(cmd)),
                                    stdout = TRUE, stderr = TRUE,
                                    env = c(env, paste0("PWD=", dir))))
    list(status = attr(out, "status") %||% 0L, text = paste(out, collapse = "\n"))
  }
  run_in <- function(dir, cmd) sh(paste0("cd ", shQuote(dir), " && ", cmd))

  r <- run_in(root, paste(
    "git init -q --bare remote.git",
    "git clone -q remote.git runner",
    "git clone -q remote.git other",
    sep = " && "))
  expect_equal(r$status, 0L, info = r$text)

  for (d in c("runner", "other")) {
    run_in(file.path(root, d),
           "git config user.email a@b && git config user.name t && git config commit.gpgsign false")
  }
  # A seed commit with the two file families the step globs over.
  r <- run_in(file.path(root, "runner"), paste(
    "mkdir -p data app",
    'printf "date,close\\n2026-11-01,1\\n" > data/price_history.csv',
    'printf "x\\n" > app/app.R',
    "git add -A",
    'git commit -qm base',
    "git push -q origin HEAD:refs/heads/main",
    "git fetch -q && git checkout -q -B main --track origin/main",
    sep = " && "))
  expect_equal(r$status, 0L, info = r$text)
  r <- run_in(file.path(root, "other"),
              "git fetch -q && git checkout -q -B main --track origin/main")
  expect_equal(r$status, 0L, info = r$text)

  list(root = root, env = env, run_in = run_in,
       runner = file.path(root, "runner"),
       other  = file.path(root, "other"),
       bare   = file.path(root, "remote.git"),
       # Execute the workflow step exactly as the runner shell would: bash -e.
       exec_step = function(run_text) {
         f <- file.path(root, "step.sh")
         writeLines(run_text, f)
         out <- suppressWarnings(system2(
           "bash", c("-e", shQuote(f)), stdout = TRUE, stderr = TRUE,
           env = c(env, paste0("PWD=", file.path(root, "runner")))))
         list(status = attr(out, "status") %||% 0L,
              text = paste(out, collapse = "\n"))
       },
       remote_log = function() {
         run_in(file.path(root, "remote.git"), "git log --oneline main")$text
       },
       remote_file = function(path) {
         run_in(file.path(root, "remote.git"),
                paste0("git show main:", path))$text
       })
}

# system2 does not honour PWD, so every command is wrapped in an explicit cd.
with_wd <- function(dir, expr) {
  old <- setwd(dir); on.exit(setwd(old), add = TRUE); force(expr)
}

test_that("a non-overlapping race recovers and the data still reaches main", {
  skip_if_not(have_tools(), "needs git, bash and python3")
  run <- commit_step_run()
  s <- scratch_remote()
  on.exit(unlink(s$root, recursive = TRUE), add = TRUE)

  # Someone pushes a CODE change while the pipeline is running. This is the
  # exact shape of run 288: app/app.R moved, no data file was touched.
  r <- s$run_in(s$other,
    'printf "y\\n" >> app/app.R && git commit -qam "code change" && git push -q')
  expect_equal(r$status, 0L, info = r$text)

  # The pipeline writes its data, then the step runs.
  s$run_in(s$runner, 'printf "2026-11-02,2\\n" >> data/price_history.csv')
  res <- with_wd(s$runner, s$exec_step(run))

  expect_equal(res$status, 0L, info = res$text)
  # The point of the whole test: the DATA is on the remote, not merely a green
  # step. Run 288 was one `git push` away from green and published nothing.
  expect_match(s$remote_file("data/price_history.csv"), "2026-11-02,2")
  # And the other side's commit was not overwritten to get it there.
  expect_match(s$remote_file("app/app.R"), "y")
  expect_match(s$remote_log(), "code change")
})

test_that("a conflicting race fails loudly and leaves the remote alone", {
  skip_if_not(have_tools(), "needs git, bash and python3")
  run <- commit_step_run()
  s <- scratch_remote()
  on.exit(unlink(s$root, recursive = TRUE), add = TRUE)

  # Two producers write the same data file -- a second dispatch of this same
  # workflow. No retry can reconcile that, and guessing which snapshot wins
  # would publish a book nothing generated.
  r <- s$run_in(s$other,
    'printf "2026-11-02,OTHER\\n" >> data/price_history.csv && git commit -qam "other data" && git push -q')
  expect_equal(r$status, 0L, info = r$text)

  s$run_in(s$runner, 'printf "2026-11-02,MINE\\n" >> data/price_history.csv')
  res <- with_wd(s$runner, s$exec_step(run))

  expect_gt(res$status, 0L)                     # fails, not silently green
  expect_match(res$text, "::error::")           # and says so in the log
  # The remote still holds the other producer's data, unforced and intact.
  expect_match(s$remote_file("data/price_history.csv"), "2026-11-02,OTHER")
  expect_false(grepl("2026-11-02,MINE", s$remote_file("data/price_history.csv")))
  # No half-finished rebase left behind for the next run to trip over.
  expect_false(dir.exists(file.path(s$runner, ".git", "rebase-merge")))
  expect_false(dir.exists(file.path(s$runner, ".git", "rebase-apply")))
})

test_that("with no race at all the step behaves exactly as before", {
  skip_if_not(have_tools(), "needs git, bash and python3")
  run <- commit_step_run()
  s <- scratch_remote()
  on.exit(unlink(s$root, recursive = TRUE), add = TRUE)

  s$run_in(s$runner, 'printf "2026-11-02,2\\n" >> data/price_history.csv')
  res <- with_wd(s$runner, s$exec_step(run))

  expect_equal(res$status, 0L, info = res$text)
  expect_match(s$remote_file("data/price_history.csv"), "2026-11-02,2")
  # The retry path did not fire, so no rebase noise in a quiet night.
  expect_false(grepl("rebasing onto", res$text))
  # Subject line still dated from the DATA, not the clock.
  expect_match(s$remote_log(), "data through 2026-11-02")
})

test_that("a run with nothing to commit is not failed by a stale local main", {
  skip_if_not(have_tools(), "needs git, bash and python3")
  run <- commit_step_run()
  s <- scratch_remote()
  on.exit(unlink(s$root, recursive = TRUE), add = TRUE)

  # git rejects this push too -- it does NOT report "up to date" when the local
  # ref merely trails the remote -- so a run that regenerated nothing would
  # fail on the retry path if the loop could not reach a clean push.
  s$run_in(s$other,
    'printf "y\\n" >> app/app.R && git commit -qam "code change" && git push -q')
  res <- with_wd(s$runner, s$exec_step(run))

  expect_equal(res$status, 0L, info = res$text)
  expect_match(s$remote_log(), "code change")
})

test_that("the push is never forced and never silenced", {
  run <- commit_step_run()
  # Comment prose is stripped first, so these checks cannot be satisfied or
  # tripped by a sentence that merely names the construct.
  code <- paste(grep("^\\s*#", strsplit(run, "\n", fixed = TRUE)[[1]],
                     invert = TRUE, value = TRUE), collapse = "\n")

  pushes <- grep("git push", strsplit(code, "\n", fixed = TRUE)[[1]], value = TRUE)
  expect_gt(length(pushes), 0L)
  for (p in pushes) {
    # --force would resolve every conflict by discarding the other producer.
    expect_false(grepl("--force|--force-with-lease|(^|\\s)-f(\\s|$)", p),
                 label = paste("forced push:", trimws(p)))
    # || true is the failure mode the step's own comment warns about.
    expect_false(grepl("\\|\\|\\s*true", p),
                 label = paste("silenced push:", trimws(p)))
    # A pipe hands the step tee's exit status, not the push's.
    expect_false(grepl("git push[^;&|]*\\|[^|]", p),
                 label = paste("piped push:", trimws(p)))
  }
  # Rebase, not merge: a merge commit on the data branch would publish a tree
  # neither pipeline produced.
  expect_false(grepl("git merge|git pull(?!\\s+--rebase)", code, perl = TRUE))
})
