# The repo root and R/ had accumulated dead copies of live files: a 1981-line
# app.R at the root shadowing app/app.R (the only one Connect Cloud deploys), a
# stale GitHub Actions workflow saved as "R/daily update", and six-month-old
# CSVs under R/data and R/app on a schema the pipeline no longer writes.
#
# Two of those were not merely untidy.
#
#   * The README's documented manual-pipeline command sourced every entry
#     list.files() returned from R/. Without `recursive`, list.files() returns
#     directories too, and it sorted R/05_run_all.R ahead of them -- a script
#     that calls run_module1() through run_module3() at top level. So the
#     documented command ran three modules against live APIs, rewrote
#     data/meta.rds, and only then died on source("R/app"), a directory, with
#     the error "cannot open the connection". "R/daily update", which is YAML,
#     was next in line. Dead debris, live breakage. (Commit 1f7adc6's message
#     says the command died on "R/daily update:1:13" before reaching
#     run_module1(). That is the error the file gives when sourced on its own;
#     the real command never got that far.)
#
#   * A second app.R is worse than clutter. An edit made to the wrong copy looks
#     applied and ships nothing -- which is how the news-staleness fix came to
#     exist in app/app.R while the root copy kept both the undated panel and the
#     duplicate output$news_feed that app/app.R:3887 records as removed.
#
# These tests guard the cleaned-up state. They assert over TRACKED files: the
# repo can only control what it commits, and an untracked scratch copy in
# somebody's working directory must not fail the suite for everyone.

# Tracked paths, byte for byte, which only `ls-files -z` gives. In line mode git
# C-quotes a path holding a byte above 0x7f unless core.quotePath is off, and
# one holding a double quote, a backslash or a control character whatever the
# config: a file named caf + U+00E9 + .rds under app/data/ comes back as
# "app/data/caf\303\251.rds", quotes included. That leading quote makes
# `"app/data/` look like a stray to the sweep below, failing the nightly over a
# file in the right place. `root` is there so a test can point this at a
# scratch repository.
#
# Read verbatim, a path reaches R as raw bytes with no declared encoding. In a
# UTF-8 locale -- the nightly's -- R's string functions mishandle one that is
# not valid UTF-8: strsplit() gives NA and grep() skips it, each with only a
# warning, so the path drops out of the check that should have seen it, and
# sub() stops with an error. So every pattern match and split on these paths
# below passes useBytes = TRUE.
git_tracked <- function(root = repo_root) {
  out <- tempfile("ls-files-")
  on.exit(unlink(out), add = TRUE)
  args <- c("-C", shQuote(root), "ls-files", "-z")
  status <- suppressWarnings(system2("git", args, stdout = out, stderr = FALSE))
  if (!identical(as.integer(status), 0L) || !file.exists(out))
    return(character(0))
  bytes <- readBin(out, "raw", n = file.size(out))
  ends  <- which(bytes == as.raw(0L))   # -z ends every path with a NUL
  vapply(seq_along(ends), function(i) {
    from <- if (i == 1L) 1L else ends[i - 1L] + 1L
    rawToChar(bytes[from:(ends[i] - 1L)])
  }, character(1))
}

# Tracked files under R/, split by whether the name says R source.
r_dir_files <- function(tracked) {
  in_r <- grep("^R/", tracked, value = TRUE, useBytes = TRUE)
  is_r <- grepl("[.]R$", in_r, useBytes = TRUE)
  list(sources = in_r[is_r], other = in_r[!is_r])
}

test_that("every tracked file under R/ is an R source the pipeline can parse", {
  # Pinned first on a listing of its own. Every tracked path is ASCII today, so
  # only this shows that, in the nightly's UTF-8 locale, a name that is not
  # valid UTF-8 is still seen and still told apart by its extension. The
  # near-misses pin the pattern: a backup whose name only contains ".R", a
  # lowercase ".r", a name ending in a bare R, a file a directory down, and an
  # R/ below the top level.
  latin <- paste0("caf", rawToChar(as.raw(0xe9)))             # Latin-1
  got <- r_dir_files(c("R/01_fundamentals.R", paste0("R/", latin, ".R"),
                       paste0("R/", latin, ".txt"), "R/03_data.R.orig",
                       "R/old.r", "R/notesR", "R/legacy/notes.yml",
                       "app/app.R", "tools/R/x.csv"))
  expect_identical(got$sources,
                   c("R/01_fundamentals.R", paste0("R/", latin, ".R")))
  expect_identical(got$other,
                   c(paste0("R/", latin, ".txt"), "R/03_data.R.orig",
                     "R/old.r", "R/notesR", "R/legacy/notes.yml"))

  tracked <- git_tracked()
  skip_if_not(length(tracked) > 0, "git ls-files unavailable")

  r_dir <- r_dir_files(tracked)
  expect_true(length(r_dir$sources) > 0, info = "no tracked R sources under R/")

  # Not an R source by name. "R/daily update" (YAML), "R/.DS_Store" and the
  # stale CSVs under R/data and R/app all failed here.
  not_r <- r_dir$other
  expect_identical(
    not_r, character(0),
    info = paste("R/ holds only pipeline modules; the README's documented",
                 "command sources everything list.files() returns from it.",
                 "Found:", paste(encodeString(not_r), collapse = ", ")))

  # Name alone is not enough: the command source()s these, so they must parse.
  unparseable <- Filter(
    function(f) inherits(tryCatch(parse(repo_path(f)), error = function(e) e),
                         "error"),
    r_dir$sources)
  expect_identical(unparseable, character(0),
                   info = paste("unparseable:",
                                paste(encodeString(unparseable), collapse = ", ")))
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
    want <- basename(grep("^R/[^/]*[.]R$", tracked, value = TRUE,
                          useBytes = TRUE))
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
# "a/b/c.csv" -> "a/", "a/b/". A file at the repo root has none. The split is
# on bytes, for the reason given above git_tracked().
dir_prefixes <- function(paths) {
  out <- character(0)
  for (p in paths) {
    parts <- strsplit(p, "/", fixed = TRUE, useBytes = TRUE)[[1]]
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

# Left to the nightly. daily-update.yml removes a stale app/app/ tree from the
# index and the disk in its commit step ("duplicate data from old pipeline").
# This file runs in the unit-test step, before the pipeline, and a failure there
# means the pipeline, manifest and commit steps never run. Flagging app/app/
# here would turn that silent self-heal into a night with no published data.
# The self-heal takes the whole subtree, so this sweep spares the whole subtree.
# (The one-app.R check above still fails on an app/app/app.R: that is a second
# app.R, not leftover output.) The list of spared trees, SELF_HEALED_PREFIXES,
# is in helper-setup.R because test-push-race.R reads it too: while it names
# app/app/, that file runs the commit step on a checkout whose main tracks
# app/app/ and fails if the tree is still there afterwards. To retire the
# self-heal, empty the list as well: that block then skips, and this sweep
# flags a tracked app/app/ again.

stray_output_dirs <- function(paths,
                              names = PIPELINE_OUTPUT_NAMES,
                              allow = PIPELINE_OUTPUT_DIRS,
                              self_healed = SELF_HEALED_PREFIXES) {
  d <- dir_prefixes(paths)
  self_healed <- as.character(self_healed)   # an emptied c() is NULL
  healed <- vapply(d, function(x) any(startsWith(x, self_healed)), logical(1))
  d <- d[!healed]
  last <- vapply(strsplit(sub("/$", "", d, useBytes = TRUE), "/",
                          fixed = TRUE, useBytes = TRUE),
                 function(x) x[length(x)], character(1))
  out <- setdiff(d[last %in% names], allow)
  # C byte order. git_tracked() hands over a non-ASCII path with no declared
  # encoding, and sort(method = "radix") throws on such a string in some input
  # orders ("Character encoding must be UTF-8, Latin-1 or bytes"), so the sort
  # key is marked as bytes.
  key <- out
  Encoding(key) <- "bytes"
  out[order(key, method = "radix")]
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
    "tools/output",                   # a FILE named like one, a level down
    "tools/database/schema.sql",      # merely CONTAINS "data"
    "R/data/master_scored.csv",       # stray: module run from R/
    "R/app/fundamentals_scored.csv",  # stray: same run, app leg
    "tests/testthat/output/x.csv",    # stray: 05_run_all.R's output/ tree
    "app/output/x.csv",               # stray: the same, run from app/
    "app/apps/data/x.csv",            # stray: the exemption covers app/app/
    "tools/myapp/app/x.csv",          #   itself, not names that merely share it
    "app/app/fundamentals_scored.csv", # left to the nightly's self-heal,
    "app/app/data/meta.rds"            # subtree and all
  )
  # The allowed and exempt lists are passed explicitly, so this pins the
  # mechanism whatever PIPELINE_OUTPUT_DIRS and SELF_HEALED_PREFIXES say.
  flag <- function(paths, self_healed = "app/app/")
    stray_output_dirs(paths, allow = c("data/", "app/", "app/data/"),
                      self_healed = self_healed)
  expect_identical(flag(listing),
                   c("R/app/", "R/data/", "app/apps/data/", "app/output/",
                     "tests/testthat/output/", "tools/myapp/app/"))

  # The app/app/ subtree is spared by the exemption and by nothing else: switch
  # the exemption off and the same listing flags all of it. An emptied list
  # written c() is NULL, and must mean the same as character(0), not an error.
  unexempt <- c("R/app/", "R/data/", "app/app/", "app/app/data/",
                "app/apps/data/", "app/output/",
                "tests/testthat/output/", "tools/myapp/app/")
  expect_identical(flag(listing, self_healed = character(0)), unexempt)
  expect_identical(flag(listing, self_healed = NULL), unexempt)

  # And the exemption list names nothing wider than the tree test-push-race.R
  # shows the commit step removing: "app/" would spare app/output/, "app/app"
  # would spare app/apps/.
  expect_true(all(SELF_HEALED_PREFIXES %in% "app/app/"),
              info = paste("SELF_HEALED_PREFIXES:",
                           paste(SELF_HEALED_PREFIXES, collapse = ", ")))

  # And the real ones are spared on their own, with no stray to hide behind.
  expect_identical(stray_output_dirs(c("data/a.csv", "app/b.csv",
                                       "app/data/c.rds")),
                   character(0))

  # A stray whose path is not ASCII is flagged and sorted like any other,
  # whether its bytes are valid UTF-8 (in this input order a plain radix sort
  # throws on it) or not (split by character in a UTF-8 locale, it drops out).
  cafe  <- paste0("caf", rawToChar(as.raw(c(0xc3, 0xa9))))   # UTF-8
  latin <- paste0("caf", rawToChar(as.raw(0xe9)))             # Latin-1
  expect_identical(flag(c(paste0("tools/", cafe, "/data/x.csv"),
                          "R/data/y.csv")),
                   c("R/data/", paste0("tools/", cafe, "/data/")))
  expect_identical(flag(paste0("tools/", latin, "/data/x.csv")),
                   paste0("tools/", latin, "/data/"))
})

test_that("no tracked data/, app/ or output/ tree exists outside the pipeline's own", {
  tracked <- git_tracked()
  skip_if_not(length(tracked) > 0, "git ls-files unavailable")

  # Positive controls. "no strays found" is only evidence if the listing was a
  # real listing of this repo: an empty or truncated one reports clean. The
  # last of these sorts near the end of the listing, so a read cut short loses
  # it.
  expect_gt(length(tracked), 100L)
  for (f in c("data/master_scored.csv", "app/data/meta.rds",
              "R/01_fundamentals.R", "tools/verify_pipeline.R"))
    expect_true(f %in% tracked, info = paste("listing is missing", f))
  expect_true(all(PIPELINE_OUTPUT_DIRS %in% dir_prefixes(tracked)),
              info = "every directory in PIPELINE_OUTPUT_DIRS must be tracked")

  strays <- stray_output_dirs(tracked)
  if (length(strays))
    # encodeString() prints a byte that is not valid UTF-8 as the escape \xe9,
    # not as a replacement character that names no file; bash's $'...' turns
    # the escape back into the byte.
    cat("Tracked output tree other than",
        paste0(paste(PIPELINE_OUTPUT_DIRS, collapse = ", "), ":"),
        paste(encodeString(strays), collapse = ", "),
        "\nIf a pipeline run left it: every module resolves its writes against",
        "the working directory, so a run from anywhere but the repo root",
        "creates a parallel tree instead of failing. Delete it and re-run from",
        "the repo root.",
        "\nIf it is deliberate (test fixtures, static assets): rename it to",
        "something not in PIPELINE_OUTPUT_NAMES",
        paste0("(", paste(PIPELINE_OUTPUT_NAMES, collapse = ", "), "),"),
        "or add it to PIPELINE_OUTPUT_DIRS in",
        "tests/testthat/test-repo-hygiene.R.\n")
  expect_identical(strays, character(0))
})

test_that("CI can list the tracked files, so the sweep above is not a free pass", {
  skip_if_not(nzchar(Sys.getenv("CI")), "only meaningful on a CI runner")
  # git_tracked() returns character(0) when git is missing or this is not a
  # checkout, and every block keyed to it then SKIPS -- green, with the hygiene
  # guarantees silently unenforced. On a runner that is a failure, not a skip.
  expect_gt(length(git_tracked()), 100L)
})

test_that("git_tracked() lists every path verbatim, so none reads as a stray", {
  skip_if_not(nzchar(Sys.which("git")), "git not on PATH")
  # The scratch repository below is written with git init and git add. An
  # inherited GIT_DIR or GIT_INDEX_FILE, which git can pass to hooks, would aim
  # those writes at whatever repository the variable names, this one included.
  aimed <- Sys.getenv(c("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE",
                        "GIT_OBJECT_DIRECTORY", "GIT_COMMON_DIR"))
  skip_if(any(nzchar(aimed)),
          paste("set in the environment:",
                paste(names(aimed)[nzchar(aimed)], collapse = ", ")))

  d <- tempfile("git-tracked-")
  dir.create(file.path(d, "app", "data"), recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  # One name per rule git quotes by in line mode -- a byte above 0x7f ("caf" +
  # U+00E9, built from raw so no locale can re-encode it), a double quote, a
  # backslash, a control character -- and one name it never quotes.
  hostile <- c(paste0("caf", rawToChar(as.raw(c(0xc3, 0xa9))), ".rds"),
               "a\"b.rds", "back\\slash.rds", "tab\tname.rds")
  on_disk <- c(hostile, "plain.rds")
  for (f in on_disk) writeBin(raw(1), file.path(d, "app", "data", f))
  # -f, so a global ignore rule such as *.rds cannot empty the fixture.
  for (a in list(c("init", "-q"), c("add", "-A", "-f")))
    system2("git", c("-C", shQuote(d), a), stdout = FALSE, stderr = FALSE)

  # Positive control. Read in line mode, every hostile name comes back quoted:
  # the accented one because quoting is forced on here, the other three under
  # any config. That quoted listing is what produced the false stray, so the
  # verbatim result below is one -z has to earn. If the fixtures stop being
  # hostile (a git that quotes less, a filesystem that renames), this fails
  # instead of the block passing for free.
  line_mode <- function(quote_path) suppressWarnings(system2(
    "git", c("-C", shQuote(d), "-c", paste0("core.quotePath=", quote_path),
             "ls-files"),
    stdout = TRUE, stderr = FALSE))
  quoted <- line_mode("true")
  expect_identical(sum(startsWith(quoted, "\"")), length(hostile),
                   info = paste("expected every hostile name quoted; got:",
                                paste(quoted, collapse = " | ")))
  expect_true(length(stray_output_dirs(quoted)) > 0L)
  # Three stay quoted with quoting turned off. They are why this block fails a
  # return to line mode even on a machine whose git config never quotes.
  expect_identical(sum(startsWith(line_mode("false"), "\"")), 3L)

  # The fix: every name listed byte for byte, all inside app/data/, no stray.
  tracked <- git_tracked(d)
  expect_length(tracked, length(on_disk))
  expect_setequal(tracked, paste0("app/data/", on_disk))
  expect_identical(stray_output_dirs(tracked), character(0))
})
