# What the walk-forward actually measures, asserted through the real callers.
#
# test-beta-neutral.R proves score_formation CAN beta-adjust when it is handed
# daily_ret and spy_ret. For over two months nothing proved that any caller
# handed them over, and none did: run_backtest, run_component_diagnostic and
# run_reversal_test each built their frame with
#     select(date, symbol, daily_alpha)
# so the capability test inside score_formation was never true. Measured on the
# 2026-12-03 book, 0 of 3 sampled formation windows entered the branch and all
# 193 symbols were scored on raw excess -- while the page reported the result as
# "risk-adjusted excess return" and published a negative verdict about a
# quantity the walk-forward had never measured.
#
# These tests therefore execute the CALLERS, not the scorer. A test that
# exercises score_formation directly cannot tell a fixed pipeline from the
# broken one; that is exactly how the broken one shipped.

pkgs_ok  <- have_pkgs("dplyr", "tibble", "tidyr", "readr", "glue")
pkgs_why <- missing_pkgs("dplyr", "tibble", "tidyr", "readr", "glue")

if (pkgs_ok) {
  suppressMessages({ library(dplyr); library(tibble) })
  SOURCED_BY_MASTER <- TRUE
  suppressMessages(try(source(repo_path("R", "00_utils.R"), local = TRUE),
                       silent = TRUE))
  suppressMessages(try(source(repo_path("R", "05_backtest.R"), local = TRUE),
                       silent = TRUE))

  # A book with dispersed betas and NO cross-sectional skill, written to disk
  # in the shape the production callers read: a three-column alpha history and
  # a per-date benchmark series beside it.
  #
  # alpha is zero for every name, so any ranking power the walk-forward reports
  # on this book is an artifact of its own construction.
# run_backtest() writes its four CSVs to data/ RELATIVE TO THE WORKING
# DIRECTORY, so calling it from tests/testthat drops a tests/testthat/data
# tree into the repo -- and calling it from the repo root overwrites the real
# published book with fixture output. That happened while this fix was being
# built: synthetic null-book figures (22 rebalances, IC +0.0053) replaced the
# live book on disk and came within one `git add` of being committed as the
# model's own validation. Every call below therefore runs in a throwaway cwd.
in_tmp <- function(expr) {
  d <- tempfile(); dir.create(d)
  owd <- setwd(d); on.exit(setwd(owd), add = TRUE)
  force(expr)
}

  write_book <- function(dir, n_days = 320, n_sym = 14, seed = 3,
                         alpha = NULL, spy = TRUE) {
    set.seed(seed)
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    d <- as.Date("2024-01-02") + seq_len(n_days) - 1
    m <- rnorm(n_days, 0.0007, 0.009)
    betas <- seq(0.6, 1.9, length.out = n_sym)
    if (is.null(alpha)) alpha <- rep(0, n_sym)
    rows <- bind_rows(lapply(seq_len(n_sym), function(i) {
      ret <- betas[i] * m + alpha[i] + rnorm(n_days, 0, 0.012)
      tibble(date = d, symbol = sprintf("S%02d", i), daily_alpha = ret - m)
    }))
    readr::write_csv(rows, file.path(dir, "alpha_history.csv"))
    if (spy)
      readr::write_csv(tibble(date = d, symbol = "SPY", spy_ret = m),
                       file.path(dir, "spy_history.csv"))
    list(path = file.path(dir, "alpha_history.csv"),
         dates = d, spy = m, betas = betas)
  }
}

test_that("the loader reconstructs daily_ret exactly, and it is an identity", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("load_alpha_history"), "05_backtest.R not sourced")

  b <- write_book(file.path(tempfile(), "d"))
  h <- suppressMessages(load_alpha_history(b$path))

  # daily_ret is not stored anywhere. It is recovered from the definition
  # daily_alpha = daily_ret - spy_ret, which makes
  # daily_ret == daily_alpha + spy_ret exact rather than approximate.
  expect_true(all(c("daily_alpha", "spy_ret", "daily_ret") %in% names(h)))
  expect_equal(h$daily_ret, h$daily_alpha + h$spy_ret)
  expect_true(all(is.finite(h$daily_ret)))

  # The join must not multiply rows. One date, one benchmark return.
  raw_n <- nrow(readr::read_csv(b$path, show_col_types = FALSE))
  expect_equal(nrow(h), raw_n)
})

test_that("a duplicated benchmark date is refused, not silently joined", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("load_alpha_history"), "load_alpha_history missing")

  dir <- file.path(tempfile(), "d")
  b <- write_book(dir)
  # Two different spy_ret values on one date: a left_join would duplicate every
  # row that matched and fit every beta on repeated observations.
  s <- readr::read_csv(file.path(dir, "spy_history.csv"), show_col_types = FALSE)
  s <- bind_rows(s, s[1, ] %>% mutate(spy_ret = spy_ret + 0.01))
  readr::write_csv(s, file.path(dir, "spy_history.csv"))
  expect_error(suppressMessages(load_alpha_history(b$path)),
               "more than one spy_ret")
})

test_that("a missing or thin benchmark series stops the run instead of scoring raw excess", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("load_alpha_history"), "load_alpha_history missing")

  # Absent entirely.
  dir <- file.path(tempfile(), "d")
  b <- write_book(dir, spy = FALSE)
  expect_error(suppressMessages(load_alpha_history(b$path)),
               "no benchmark series")

  # Present but covering too little. This is the failure mode that produces no
  # visible error of its own: NA betas drop those symbols from the sample and
  # the backtest reports a clean number computed over an unstated subset.
  dir2 <- file.path(tempfile(), "d")
  b2 <- write_book(dir2)
  s <- readr::read_csv(file.path(dir2, "spy_history.csv"), show_col_types = FALSE)
  readr::write_csv(utils::head(s, 40), file.path(dir2, "spy_history.csv"))
  expect_error(suppressMessages(load_alpha_history(b2$path)),
               "covers only")

  # And the floor is a real threshold, not a formality: a book just inside it
  # must still load.
  dir3 <- file.path(tempfile(), "d")
  b3 <- write_book(dir3)
  s3 <- readr::read_csv(file.path(dir3, "spy_history.csv"), show_col_types = FALSE)
  keep <- utils::head(s3, ceiling(0.95 * nrow(s3)))
  readr::write_csv(keep, file.path(dir3, "spy_history.csv"))
  expect_no_error(suppressMessages(load_alpha_history(b3$path)))
})

test_that("every production caller supplies the beta inputs, proven by instrumentation", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("run_backtest"), "05_backtest.R not sourced")

  # The claim under test is about the CALLERS, so score_formation is replaced
  # with a probe that records the columns it was handed. Asserting on
  # score_formation's own behaviour cannot distinguish a fixed caller from a
  # broken one -- the entire defect lived in the gap between the two.
  seen <- new.env(); seen$cols <- list()
  real <- score_formation
  probe <- function(fm, ...) {
    seen$cols[[length(seen$cols) + 1L]] <- names(fm)
    real(fm, ...)
  }

  dir <- file.path(tempfile(), "d")
  b <- write_book(dir, n_days = 320)

  for (fn in c("run_backtest", "run_component_diagnostic")) {
    seen$cols <- list()
    local({
      f <- get(fn)
      e <- new.env(parent = environment(f))
      assign("score_formation", probe, envir = e)
      environment(f) <- e
      in_tmp(suppressMessages(try(f(b$path), silent = TRUE)))
    })
    expect_gt(length(seen$cols), 0L)
    # Every single call, not merely one of them.
    for (cn in seen$cols)
      expect_true(all(c("daily_ret", "spy_ret") %in% cn),
                  label = paste(fn, "handed score_formation:",
                                paste(cn, collapse = ", ")))
  }
})

test_that("the forward leg is measured on the residual, not on raw excess", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("run_backtest"), "05_backtest.R not sourced")

  dir <- file.path(tempfile(), "d")
  b <- write_book(dir, n_days = 320)
  bt <- in_tmp(suppressMessages(run_backtest(b$path)))
  skip_if(is.null(bt), "fixture produced no rebalances")

  # Both bases are published, and they are different quantities. If the forward
  # leg had stayed on raw excess these two would be equal.
  expect_true(all(c("q1_ann_alpha", "q1_ann_excess", "forward_basis")
                  %in% names(bt$headline)))
  expect_identical(bt$headline$forward_basis[1], "beta_adjusted_residual")
  expect_false(isTRUE(all.equal(bt$headline$q1_ann_alpha[1],
                                bt$headline$q1_ann_excess[1])))
  expect_true(all(c("ann_alpha", "ann_excess") %in% names(bt$summary)))

  # On a book of dispersed betas with zero skill, the two bases must disagree
  # on the bottom bucket in the direction the fix is about: raw excess pays a
  # high-beta name for carrying market risk while the market rises.
  expect_true(any(abs(bt$summary$ann_alpha - bt$summary$ann_excess) > 1e-6))
})

test_that("the walk-forward does not manufacture significance on a zero-alpha book", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("run_backtest"), "05_backtest.R not sourced")

  # The formation and forward legs share one beta estimate per symbol, which
  # contributes S*M*Var(beta_hat) to the cross-sectional covariance, where S
  # and M are the formation and forward market returns. That term is an
  # artifact, not skill, and in a market that rose over both windows its sign
  # is positive -- so the construction could in principle produce a positive IC
  # out of nothing.
  #
  # Measured bound: under a zero-alpha null the real pipeline reports
  # IC +0.0085 and t_nw +0.425 (193 symbols, 751 dates), against +0.0756 and
  # +2.212 on the live book -- an order of magnitude apart. This keeps the bound
  # in the suite so it is re-checked rather than remembered.
  # Fixture scale is load-bearing and was calibrated, not guessed. A 16-symbol
  # book over 340 days yields 8 rebalances, and a Spearman IC over 16 points is
  # so noisy that pure noise reached t_nw -7.0: any bound that such a fixture
  # passes would be vacuous. At 100 symbols over 650 days the walk-forward gets
  # 22 rebalances and five seeds of pure noise measured |IC| <= 0.021 and
  # |t_nw| <= 0.79, which leaves real headroom under the bar below.
  ics <- c(); ts <- c()
  for (sd_ in 1:3) {
    dir <- file.path(tempfile(), "d")
    b <- write_book(dir, n_days = 650, n_sym = 100, seed = 300 + sd_)
    bt <- in_tmp(suppressMessages(run_backtest(b$path)))
    if (is.null(bt)) next
    ics <- c(ics, bt$headline$mean_rank_ic[1])
    ts  <- c(ts,  bt$headline$ic_t_stat_nw[1])
  }
  skip_if(length(ics) < 2, "fixtures produced too few rebalances")

  # No run on a null book may clear the bar the page branches its verdict on.
  expect_lt(max(abs(ts), na.rm = TRUE), 2)
  # And the IC itself must stay small. 0.04 is generous -- roughly half the
  # live book's +0.0756 -- so this fails on a construction that inflates, not
  # on ordinary sampling noise at this fixture size.
  expect_lt(mean(abs(ics), na.rm = TRUE), 0.04)
})

test_that("a real edge is still detected, so the null test above is not vacuous", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("run_backtest"), "05_backtest.R not sourced")

  # The companion to the null: if the previous block passed because the
  # harness detects nothing at all, both would be meaningless.
  dir <- file.path(tempfile(), "d")
  b <- write_book(dir, n_days = 650, n_sym = 100, seed = 11,
                  alpha = seq(-0.0012, 0.0012, length.out = 100))
  bt <- in_tmp(suppressMessages(run_backtest(b$path)))
  skip_if(is.null(bt), "fixture produced no rebalances")
  expect_gt(bt$headline$mean_rank_ic[1], 0.10)
  expect_gt(bt$headline$q1_ann_alpha[1], bt$headline$q5_ann_alpha[1])
})

test_that("the callers read the accumulating alpha history, not the price file", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("run_backtest"), "05_backtest.R not sourced")

  # Repointing these three at price_history.csv is the other obvious way to
  # obtain daily_ret and spy_ret, and it would pass every behavioural test in
  # the suite while silently shortening the measured history: alpha_history
  # accumulates past the 1095-day price pull, so on the 2026-12-03 book it was
  # 768 dates deep against price_history's 752, and that gap widens every
  # night. Nothing else in the suite pins the source file.
  src <- paste(readLines(repo_path("R", "05_backtest.R")), collapse = "\n")
  n_alpha <- length(gregexpr('history_path = "data/alpha_history\\.csv"',
                             src)[[1]])
  expect_gte(n_alpha, 3L)
  expect_false(grepl('history_path = "data/price_history\\.csv"', src))

  # And the benchmark path must be derived from the history's own directory, so
  # a caller cannot read one tree's history against another tree's SPY series.
  expect_match(src, "spy_path = file\\.path\\(dirname\\(history_path\\)")
})

test_that("resid_or_excess keeps the two fallback cases distinct", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("resid_or_excess"), "05_backtest.R not sourced")

  # No usable beta -> NA. The symbol is not ranked at all. Falling back to raw
  # excess here is what the live model refuses to do: once a feed goes thin
  # every date falls through and the whole window becomes the abandoned metric.
  expect_true(is.na(resid_or_excess(0.02, 0.01, NA_real_, 0.01)))

  # A single missing return on an otherwise fine symbol -> raw excess for that
  # row only, which is what keeps alpha_history's pre-pull dates usable.
  expect_equal(resid_or_excess(NA_real_, 0.01, 1.2, 0.013), 0.013)
  expect_equal(resid_or_excess(0.02, NA_real_, 1.2, 0.013), 0.013)

  # The ordinary case.
  expect_equal(resid_or_excess(0.02, 0.01, 1.2, 0.01), 0.02 - 1.2 * 0.01)

  # Vectorised, and the cases must not bleed into one another.
  got <- resid_or_excess(c(0.02, NA, 0.03), c(0.01, 0.01, 0.01),
                         c(1.2, 1.2, NA), c(0.01, 0.013, 0.02))
  expect_equal(got[1], 0.02 - 1.2 * 0.01)
  expect_equal(got[2], 0.013)
  expect_true(is.na(got[3]))
})

test_that("the reversal leg hedges with a beta it could not have fitted in-window", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("rebalance_betas"), "05_backtest.R not sourced")

  # REVERSAL_FORMATIONS starts at 5 days and compute_beta needs 20 paired
  # observations, so a formation-window beta would be NA for every symbol and
  # the leg would quietly empty out. It uses a fixed trailing window instead.
  dir <- file.path(tempfile(), "d")
  b <- write_book(dir, n_days = 320)
  h <- suppressMessages(load_alpha_history(b$path))
  dts <- sort(unique(h$date))

  bt <- rebalance_betas(h, dts, 200L)
  expect_true(all(is.finite(bt$beta)))
  expect_gt(nrow(bt), 10L)

  # Lookahead is the one error that would invalidate the whole leg, and it has
  # to be detected from the FUNCTION'S OUTPUT, not from arithmetic rewritten in
  # the test. An earlier version of this block recomputed the window bounds here
  # and asserted they ended before the rebalance date -- which is a statement
  # about the test's own two lines, true no matter what rebalance_betas does.
  # Changing dates[lo:(ix - 1L)] to dates[lo:ix] in the source left it passing.
  #
  # Instead: plant one enormous, perfectly market-correlated bar ON the
  # rebalance date. A window that ends at ix - 1 cannot see it and returns the
  # clean beta; a window that includes ix is dragged measurably toward it.
  ix <- 200L
  spike <- h
  hit <- spike$date == dts[ix]
  spike$spy_ret[hit] <- 0.10
  spike$daily_ret[hit] <- 0.80          # beta 8 for that single session
  spike$daily_alpha[hit] <- spike$daily_ret[hit] - spike$spy_ret[hit]

  got    <- rebalance_betas(spike, dts, ix)
  lo     <- max(1L, ix - 126L)
  excl   <- spike %>% filter(date %in% dts[lo:(ix - 1L)]) %>% group_by(symbol) %>%
    summarize(b = compute_beta(daily_ret, spy_ret), .groups = "drop")
  incl   <- spike %>% filter(date %in% dts[lo:ix]) %>% group_by(symbol) %>%
    summarize(b = compute_beta(daily_ret, spy_ret), .groups = "drop")

  # The spike must actually move beta, or the fixture proves nothing.
  expect_gt(max(abs(incl$b - excl$b)), 0.5)
  # And the function must match the window that EXCLUDES the rebalance date.
  expect_equal(got$beta[order(got$symbol)], excl$b[order(excl$symbol)])
  expect_false(isTRUE(all.equal(got$beta[order(got$symbol)],
                                incl$b[order(incl$symbol)])))

  # Clamped at the start of the series rather than indexing below 1.
  expect_no_error(rebalance_betas(h, dts, 30L))

  # A 5-day window genuinely cannot produce one, which is why the helper exists.
  short <- h %>% filter(date %in% dts[196:200]) %>% group_by(symbol) %>%
    summarize(b = compute_beta(daily_ret, spy_ret), .groups = "drop")
  expect_true(all(is.na(short$b)))
})

test_that("the producer actually writes the benchmark series, executed not grepped", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(have_pkgs("glue"), "glue missing")

  # The walk-forward's whole fix depends on a file module 2 writes, and nothing
  # ran that code: disabling the write left every assertion in this file
  # passing. A source grep for write_csv would be satisfied by a line that
  # writes the wrong frame to the wrong path, so the block is lifted out of
  # R/02_momentum.R and EXECUTED against a fixture instead.
  src <- readLines(repo_path("R", "02_momentum.R"), warn = FALSE)
  b <- grep("^  spy_history_path <- ", src)
  e <- grep('^               "\\(\\{min\\(spy_hist_out\\$date\\)\\} to \\{max', src)
  if (length(e) != 1) e <- grep("spy_history\\.csv now has", src) + 1L
  skip_if(length(b) != 1 || length(e) != 1, "spy_history block markers moved")
  frag <- paste(src[b:e], collapse = "\n")
  expect_match(frag, "merge_history")      # it must MERGE, not clobber history

  suppressMessages({ library(readr); library(glue) })
  try(source(repo_path("R", "00_utils.R"), local = TRUE), silent = TRUE)
  skip_if_not(exists("merge_history"), "00_utils.R not sourced")

  dir <- tempfile(); dir.create(file.path(dir, "data"), recursive = TRUE)
  # The block's path is anchored with repo_file(), which walks up for the
  # marker R/00_utils.R. A bare tempdir has no such ancestor, so the lifted
  # block would either abort or resolve to the REAL checkout and overwrite the
  # published data/spy_history.csv. Give the fixture that marker and the
  # anchoring resolves here -- which means this test now exercises the
  # anchoring too, rather than stubbing it out.
  dir.create(file.path(dir, "R"), recursive = TRUE)
  file.copy(repo_path("R", "00_utils.R"), file.path(dir, "R", "00_utils.R"))
  real_spy <- repo_path("data", "spy_history.csv")
  real_before <- if (file.exists(real_spy)) file.size(real_spy) else NA_real_
  owd <- setwd(dir); on.exit(setwd(owd), add = TRUE)

  d <- as.Date("2025-01-01") + 0:99
  env <- new.env(parent = environment())
  # The block reads a per-date `spy_ret` frame and HISTORY_KEEP_DAYS, exactly as
  # run_module2 supplies them.
  assign("spy_ret", tibble(date = d, spy_ret = seq(0.001, 0.002, length.out = 100)), env)
  assign("HISTORY_KEEP_DAYS", 1120, env)
  eval(parse(text = frag), envir = env)

  expect_true(file.exists("data/spy_history.csv"))
  # It wrote HERE, not into the checkout. Without this the assertions above
  # would pass just as happily against the real published file.
  expect_true(startsWith(normalizePath("data/spy_history.csv", winslash = "/"),
                         normalizePath(dir, winslash = "/")))
  if (!is.na(real_before))
    expect_equal(file.size(real_spy), real_before)
  got <- readr::read_csv("data/spy_history.csv", show_col_types = FALSE)
  expect_equal(nrow(got), 100L)
  expect_true(all(c("date", "symbol", "spy_ret") %in% names(got)))
  expect_equal(sort(unique(got$symbol)), "SPY")
  # One row per date: a duplicate here multiplies rows in the backtest's join.
  expect_equal(anyDuplicated(got$date), 0L)

  # A second run must MERGE with what is on disk, not truncate it to the new
  # pull. alpha_history accumulates past the price window and the benchmark
  # series has to keep pace or load_alpha_history's coverage floor fires.
  d2 <- max(d) + 1:10
  assign("spy_ret", tibble(date = d2, spy_ret = rep(0.003, 10)), env)
  eval(parse(text = frag), envir = env)
  got2 <- readr::read_csv("data/spy_history.csv", show_col_types = FALSE)
  expect_equal(nrow(got2), 110L)
  expect_true(all(d %in% got2$date))
  expect_true(all(d2 %in% got2$date))

  # And a pull that returns two values for one date must be refused outright.
  assign("spy_ret", tibble(date = c(d2[1], d2[1]), spy_ret = c(0.004, 0.005)), env)
  expect_error(eval(parse(text = frag), envir = env), "one row per date")
})

test_that("the disclaimer gate and the methodology verdict use one significance bar", {
  skip_if_not(pkgs_ok, pkgs_why)
  app <- repo_path("app", "app.R")
  skip_if_not(file.exists(app), "app.R not present")
  code <- readLines(app, warn = FALSE)

  # Two independent statements of one fact is how this page previously came to
  # assert a rejection its own evidence tab contradicted. The session gate
  # every visitor sees first and the Methodology verdict both branch on the
  # corrected IC t-statistic, and they must branch at the SAME value: on the
  # residual basis that t moved from 1.35 to 2.21, straddling the bar, so a
  # mismatch would have shipped the gate saying "no demonstrated predictive
  # power" above a tab saying the relationship clears the conventional bar.
  gate <- grep("sig_now *<- ", code, value = TRUE)
  meth <- grep("mom_ic_sig *<- *!is\\.na", code, value = TRUE)
  expect_length(gate, 1L)
  expect_length(meth, 1L)

  # Evaluate both decisions over a grid spanning the bar, including the exact
  # boundary, and require identical verdicts. This is behavioural: it fails if
  # either side's threshold or comparison operator is edited alone.
  gate_f <- eval(parse(text = paste0(
    "function(t_show) { ", sub(".*?(sig_now *<-)", "\\1", gate), "; sig_now }")))
  meth_f <- eval(parse(text = paste0(
    "function(ic_t_used) { ", sub(".*?(mom_ic_sig *<-)", "\\1", meth),
    "; mom_ic_sig }")))
  grid <- c(-3, -2.21, -2.0000001, -2, -1.9999999, -1.35, 0, 1.35,
            1.9999999, 2, 2.0000001, 2.21, 3.31, NA_real_)
  for (t in grid)
    expect_identical(gate_f(t), meth_f(t),
                     label = paste("the two significance decisions disagree at t =", t))

  # And the bar must be the conventional one, stated once on each side.
  expect_match(gate, ">= 2")
  expect_match(meth, ">= 2")
})
