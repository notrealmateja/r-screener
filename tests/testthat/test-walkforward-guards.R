# The short-history guards in the three walk-forward functions.
#
# All three were written as `starts <- seq(from, to, by = REBAL_DAYS)` followed
# by `if (length(starts) == 0) { message(...); return(NULL) }`. That check can
# never fire. With a positive `by` and `to` below `from`, R's seq.default
# raises "wrong sign in 'by' argument" rather than returning a zero-length
# vector, so control never reaches the `if`: a history too short for the test
# died on an opaque error instead of the explanation the message was written to
# give, and the explanation itself was unreachable code for as long as it
# existed. Nothing in the suite called these functions, which is how three
# copies of a dead guard survived.
#
# These tests assert the behaviour the guard is for -- a clean NULL and a
# message that names the requirement -- on both sides of each boundary, and
# pin the seq() semantics that made the original shape dead, so a future
# refactor back to post-seq checking fails here.

pkgs_ok  <- have_pkgs("dplyr", "readr", "tibble", "tidyr", "glue")
pkgs_why <- missing_pkgs("dplyr", "readr", "tibble", "tidyr", "glue")

# SOURCED_BY_MASTER suppresses the auto-run at the bottom of the module, so the
# source() costs nothing; local = TRUE puts the definitions where the blocks
# below can see them. The error, if any, is KEPT rather than swallowed by
# try(silent = TRUE): the block below has to tell a missing package (a
# dependency, so a skip) apart from a module that is broken or whose functions
# have been renamed (the subject under test, so a failure). Measured in this
# session: at this commit the source() returns no error and defines all three
# functions plus FORMATION_DAYS, HOLD_DAYS and REVERSAL_FORMATIONS.
src_err <- ""   # "" means no error; only read when pkgs_ok, which skips first
if (pkgs_ok) {
  suppressMessages({ library(dplyr); library(readr); library(tibble) })
  SOURCED_BY_MASTER <- TRUE
  src_err <- tryCatch({
    suppressMessages(source(repo_path("R", "05_backtest.R"), local = TRUE))
    ""
  }, error = function(e) conditionMessage(e))
}

# A synthetic alpha history with exactly n trading days and three symbols,
# plus the benchmark leg beside it.
#
# Values are irrelevant: every path under test returns before using them. The
# SPY file is not optional any more, though. load_alpha_history refuses to run
# a walk-forward without it rather than falling back to raw excess, and it
# looks for it in the history's own directory -- so the two files have to be
# written into one tempdir, not to two separate tempfile() paths.
short_history <- function(n) {
  d <- as.Date("2024-01-02") + seq_len(n) - 1
  g <- expand.grid(date = d, symbol = c("AAA", "BBB", "CCC"),
                   stringsAsFactors = FALSE)
  g$daily_alpha <- 0.001
  dir <- tempfile(); dir.create(dir)
  p <- file.path(dir, "alpha_history.csv")
  readr::write_csv(g[, c("date", "symbol", "daily_alpha")], p)
  readr::write_csv(data.frame(date = d, symbol = "SPY", spy_ret = 0.0005),
                   file.path(dir, "spy_history.csv"))
  p
}

test_that("seq() throws rather than returning length zero, which is why the old guard was dead", {
  # This is the fact the three functions were written against and got wrong.
  # If a future R release makes seq() return integer(0) here, the original
  # post-seq shape would start working and this test should be revisited --
  # but the pre-seq checks below remain correct either way.
  expect_error(seq(127, 126, by = 21), "wrong sign")
  expect_error(seq(127, 100, by = 21), "wrong sign")
  expect_length(seq(127, 127, by = 21), 1)   # the boundary is inclusive
})

test_that("each walk-forward function guards its own requirement", {
  skip_if_not(pkgs_ok, pkgs_why)

  # The only dependency that may skip this block is an absent package, handled
  # above. From here down the operands are the subject under test, so they must
  # FAIL: a skip whose condition IS the defect reads as a pass. Measured in
  # this session: renaming run_reversal_test in R/05_backtest.R took this block
  # from 15 assertions to a single skip with ZERO failures under the previous
  # in-block skip_if_not(exists(...)).
  expect_identical(src_err, "", label = "R/05_backtest.R source error")
  fns  <- c("run_backtest", "run_component_diagnostic", "run_reversal_test")
  here <- environment()
  gone <- fns[!vapply(fns, exists, logical(1), where = here, mode = "function")]
  expect_identical(gone, character(0),
                   label = paste("walk-forward entry points not defined:",
                                 paste(gone, collapse = ", ")))
  # Nothing below can run without them, and the failure is already recorded, so
  # returning keeps one named red mark instead of burying it under an opaque
  # "object not found". This is a return after a failure, not a skip.
  if (length(gone)) return(invisible(NULL))

  cases <- list(
    list(fn = run_backtest,              need = FORMATION_DAYS + HOLD_DAYS + 1,
         name = "run_backtest"),
    list(fn = run_component_diagnostic,  need = FORMATION_DAYS + HOLD_DAYS + 1,
         name = "run_component_diagnostic"),
    # The reversal leg starts at max(REVERSAL_FORMATIONS) + 1, not
    # FORMATION_DAYS + 1, so its requirement is its own and is lower.
    list(fn = run_reversal_test,         need = max(REVERSAL_FORMATIONS) + HOLD_DAYS + 1,
         name = "run_reversal_test")
  )

  for (cs in cases) {
    p <- short_history(cs$need - 1)
    # A clean NULL, not an error. Before the fix this raised
    # "wrong sign in 'by' argument" from seq.default.
    got <- NULL
    expect_no_error(got <- suppressMessages(cs$fn(p)))
    expect_null(got, label = paste(cs$name, "on", cs$need - 1, "days"))

    # And the message names the requirement, which is the whole point of
    # reaching the guard rather than dying in seq().
    msgs <- capture_messages(cs$fn(p))
    expect_true(any(grepl("Not enough history", msgs, fixed = TRUE)),
                label = paste(cs$name, "explains why it stopped"))
    expect_true(any(grepl(as.character(cs$need), msgs, fixed = TRUE)),
                label = paste(cs$name, "names the day requirement"))

    # The other side of the boundary: at exactly the requirement the guard
    # must NOT fire. Whether the run then produces output depends on the
    # synthetic data, so only the guard's own message is asserted absent.
    msgs_ok <- suppressWarnings(tryCatch(capture_messages(cs$fn(short_history(cs$need))),
                                         error = function(e) character()))
    expect_false(any(grepl("Not enough history", msgs_ok, fixed = TRUE)),
                 label = paste(cs$name, "does not fire at exactly the requirement"))
  }
})
