# The repo root and R/ had accumulated dead copies of live files: a 1981-line
# app.R at the root shadowing app/app.R (the only one Connect Cloud deploys), a
# stale GitHub Actions workflow saved as "R/daily update", and six-month-old
# CSVs under R/data and R/app on a schema the pipeline no longer writes.
#
# Two of those were not merely untidy.
#
#   * "R/daily update" is YAML. The README's documented manual-pipeline command
#     sources every file list.files() returns from R/, so the documented command
#     died on "R/daily update:1:13: unexpected symbol" before it ever reached
#     run_module1(). Dead debris, live breakage.
#
#   * A second app.R is worse than clutter. An edit made to the wrong copy looks
#     applied and ships nothing -- which is how the news-staleness fix came to
#     exist in app/app.R while the root copy kept both the undated panel and the
#     duplicate output$news_feed that app/app.R:3887 records as removed.
#
# These tests guard the cleaned-up state. They assert over TRACKED files: the
# repo can only control what it commits, and an untracked scratch copy in
# somebody's working directory must not fail the suite for everyone.

git_tracked <- function() {
  out <- suppressWarnings(
    system2("git", c("-C", shQuote(repo_root), "ls-files"),
            stdout = TRUE, stderr = FALSE))
  if (!length(out) || !is.null(attr(out, "status"))) character(0) else out
}

test_that("every tracked file under R/ is an R source the pipeline can parse", {
  tracked <- git_tracked()
  skip_if_not(length(tracked) > 0, "git ls-files unavailable")

  in_r <- grep("^R/", tracked, value = TRUE)
  expect_true(length(in_r) > 0, info = "no tracked files under R/ at all")

  # Not an R source by name. "R/daily update" (YAML), "R/.DS_Store" and the
  # stale CSVs under R/data and R/app all failed here.
  not_r <- in_r[!grepl("[.]R$", in_r)]
  expect_identical(
    not_r, character(0),
    info = paste("R/ holds only pipeline modules; the README's documented",
                 "command sources everything list.files() returns from it.",
                 "Found:", paste(not_r, collapse = ", ")))

  # Name alone is not enough: the command source()s these, so they must parse.
  unparseable <- Filter(
    function(f) inherits(tryCatch(parse(repo_path(f)), error = function(e) e),
                         "error"),
    in_r[grepl("[.]R$", in_r)])
  expect_identical(unparseable, character(0),
                   info = paste("unparseable:", paste(unparseable, collapse = ", ")))
})

test_that("only one app.R is tracked, and it is the one the workflow deploys", {
  tracked <- git_tracked()
  skip_if_not(length(tracked) > 0, "git ls-files unavailable")

  app_rs <- tracked[basename(tracked) == "app.R"]
  expect_identical(
    app_rs, "app/app.R",
    info = paste("exactly one app.R may be committed, at app/app.R; a second",
                 "copy makes an edit to the wrong file look applied.",
                 "Found:", paste(app_rs, collapse = ", ")))

  # Make the dependency explicit rather than implied: the deploy names this file.
  wf <- repo_path(".github", "workflows", "daily-update.yml")
  skip_if_not(file.exists(wf), "workflow not present")
  txt <- paste(readLines(wf, warn = FALSE), collapse = "\n")

  expect_match(txt, 'writeManifest\\(\\s*appDir\\s*=\\s*"app"\\s*,\\s*appPrimaryDoc\\s*=\\s*"app\\.R"',
               info = "the manifest must be written for appDir 'app' with app.R as primary doc")
  expect_match(txt, 'appDir\\s*=\\s*"app"\\s*,[^)]*appName',
               info = "deployApp must deploy appDir 'app'")
})

test_that("the README's pipeline command survives Rscript -e, backslashes and all", {
  readme <- repo_path("README.md")
  lines  <- readLines(readme, warn = FALSE)

  cmd <- grep("list\\.files\\(\\s*\"R\"", lines, value = TRUE)
  expect_true(length(cmd) == 1,
              info = "expected exactly one documented list.files(\"R\") command")

  pat <- sub('.*list\\.files\\(\\s*"R"\\s*,\\s*pattern\\s*=\\s*"([^"]*)".*', "\\1", cmd)
  expect_false(identical(pat, cmd),
               info = "the documented command must filter R/ by pattern, not source everything")

  # Rscript -e collapses backslash pairs before R parses the expression, so a
  # regex written as "\\.R$" reaches R as "\.R$" and dies with
  #   '\.' is an unrecognized escape in character string
  # It takes FOUR backslashes to survive, which nobody will maintain correctly.
  # A bracket class needs none, so require that the pattern carries no
  # backslash at all.
  expect_false(grepl("\\\\", pat, fixed = FALSE),
               info = paste("pattern must avoid backslashes: Rscript -e eats them.",
                            "Use a bracket class like [.]R$ instead. Got:", pat))

  # With no backslash to collapse, what R receives is byte-identical to what the
  # README shows, so evaluating the pattern here is faithful to the real run.
  sel <- list.files(repo_path("R"), pattern = pat)
  tracked <- git_tracked()
  if (length(tracked)) {
    want <- basename(grep("^R/[^/]*[.]R$", tracked, value = TRUE))
    expect_setequal(sel, want)
  }
  expect_true(length(sel) > 0, info = "the documented command would source nothing")
})

# ---------------------------------------------------------------------------
# A tracked output tree outside the places the pipeline writes.
#
# The check above is scoped to R/ and keys off the file EXTENSION: it caught
# R/data/*.csv because a .csv is not a .R, not because it was a data/ tree in
# the wrong place. So it says nothing about a stray output tree anywhere else --
# tools/data/, sql/data/, tests/testthat/data/ would all pass it, and so would
# R/data/helper.R.
#
# That is worth closing because the cause is still live. Every module resolves
# its output paths against the WORKING DIRECTORY:
#
#   if (!dir.exists("data")) dir.create("data", recursive = TRUE)
#   write_csv(merged, "data/fundamentals_scored.csv")
#
# Run a module from anywhere but the repo root and it does not fail -- it
# silently creates a parallel tree and fills it. R/data/ and R/app/ were exactly
# that, left by the "cd R" pipeline run in "R/daily update", and they stayed
# committed for six months. A `git add -A` from a stray run is all it takes
# again, and a parallel book is the kind of debris the next reader mistakes for
# the real one.
#
# So this asserts the invariant directly rather than by extension: the only
# tracked directories named after a pipeline output are the ones the pipeline
# and the deploy actually use.

# Every directory prefix of a tracked path, each with a trailing slash.
# "a/b/c.csv" -> "a/", "a/b/". A file at the repo root has none.
dir_prefixes <- function(paths) {
  out <- character(0)
  for (p in paths) {
    parts <- strsplit(p, "/", fixed = TRUE)[[1]]
    if (length(parts) < 2L) next                 # root-level file
    parts <- parts[-length(parts)]               # the basename is not a dir
    for (i in seq_along(parts))
      out <- c(out, paste0(paste(parts[seq_len(i)], collapse = "/"), "/"))
  }
  unique(out)
}

# Directory prefixes whose LAST component names one of the pipeline's output
# directories, minus the ones it is supposed to write. Matching on the last
# component and not with a substring is deliberate: "tools/database/" contains
# "data" and is not an output tree.
PIPELINE_OUTPUT_NAMES <- c("data", "app", "output")
PIPELINE_OUTPUT_DIRS  <- c("data/",          # the published book, repo root
                           "app/",           # the CSVs the deploy bundles
                           "app/data/")      # the .rds files beside them

stray_output_dirs <- function(paths,
                              names = PIPELINE_OUTPUT_NAMES,
                              allow = PIPELINE_OUTPUT_DIRS) {
  d <- dir_prefixes(paths)
  last <- vapply(strsplit(sub("/$", "", d), "/", fixed = TRUE),
                 function(x) x[length(x)], character(1))
  sort(setdiff(d[last %in% names], allow), method = "radix")
}

test_that("the stray-output-tree detector flags a parallel tree and spares the real ones", {
  # The repo is clean once this branch lands, so the sweep below would pass for
  # free on a detector that found nothing ever. Pin the mechanism against a
  # listing that contains known strays and known near-misses.
  listing <- c(
    "data/master_scored.csv",         # the live book
    "app/master_scored.csv",          # the copy the deploy bundles
    "app/data/meta.rds",              # the .rds beside it
    "R/01_fundamentals.R",
    "app/manifest.json",
    "sql/prices.csv",
    "data.csv",                       # a FILE, not a directory
    "tools/database/schema.sql",      # merely CONTAINS "data"
    "R/data/master_scored.csv",       # stray: module run from R/
    "R/app/fundamentals_scored.csv",  # stray: same run, app leg
    "tests/testthat/output/x.csv"     # stray: 05_run_all.R's output/ tree
  )
  expect_identical(stray_output_dirs(listing),
                   c("R/app/", "R/data/", "tests/testthat/output/"))

  # And the real ones are spared on their own, with no stray to hide behind.
  expect_identical(stray_output_dirs(c("data/a.csv", "app/b.csv",
                                       "app/data/c.rds")),
                   character(0))
})

test_that("no tracked data/, app/ or output/ tree exists outside the pipeline's own", {
  tracked <- git_tracked()
  skip_if_not(length(tracked) > 0, "git ls-files unavailable")

  # Positive controls. "no strays found" is only evidence if the listing was a
  # real listing of this repo: an empty or truncated one reports clean.
  expect_gt(length(tracked), 100L)
  for (f in c("data/master_scored.csv", "app/data/meta.rds",
              "R/01_fundamentals.R"))
    expect_true(f %in% tracked, info = paste("listing is missing", f))
  expect_true(all(PIPELINE_OUTPUT_DIRS %in% dir_prefixes(tracked)),
              info = "the three real output dirs must all be tracked")

  strays <- stray_output_dirs(tracked)
  if (length(strays))
    cat("Tracked output tree outside data/, app/ and app/data/:",
        paste(strays, collapse = ", "),
        "\nEvery module resolves its writes against the working directory, so",
        "running one from anywhere but the repo root creates a parallel tree",
        "instead of failing. Delete it and re-run from the repo root.\n")
  expect_identical(strays, character(0))
})

test_that("CI can list the tracked files, so the sweep above is not a free pass", {
  skip_if_not(nzchar(Sys.getenv("CI")), "only meaningful on a CI runner")
  # git_tracked() returns character(0) when git is missing or this is not a
  # checkout, and every block keyed to it then SKIPS -- green, with the hygiene
  # guarantees silently unenforced. On a runner that is a failure, not a skip.
  expect_gt(length(git_tracked()), 100L)
})
