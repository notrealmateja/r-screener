# Scoring on the part of a return the market does not explain.
#
# Until 2026-09-23 the score ranked on raw excess over SPY, which rewards a
# stock for carrying market risk while the market rises. On the walk-forward
# curve the ranking had actually inverted: the bottom quintile beat the top by
# 8.7 points a year. These tests pin the new behaviour and, more importantly,
# pin the property that makes it safe — beta is estimated inside the formation
# window and never carried in from outside it.

pkgs_ok  <- have_pkgs("dplyr", "tibble", "tidyr", "readr", "glue")
pkgs_why <- missing_pkgs("dplyr", "tibble", "tidyr", "readr", "glue")

if (pkgs_ok) {
  suppressMessages({ library(dplyr); library(tibble) })
  SOURCED_BY_MASTER <- TRUE
  suppressMessages(try(source(repo_path("R", "05_backtest.R"), local = TRUE), silent = TRUE))

  # A stock that is exactly 1.5x the market has no skill whatsoever. Raw excess
  # still rewards it in a rising market; the residual correctly reports zero.
  # score_formation needs at least N_BUCKETS * 2 symbols, so build a small
  # cross-section: six names that are pure market exposure at increasing beta
  # and no skill, and six low-beta names with a steady genuine edge.
  synth <- function(n = 140, seed = 7) {
    set.seed(seed)
    dts <- as.Date("2025-01-01") + seq_len(n)
    spy <- rnorm(n, 0.0008, 0.008)
    betas <- c(1.2, 1.4, 1.6, 1.8, 2.0, 2.2)
    pure <- bind_rows(lapply(seq_along(betas), function(i)
      tibble(date = dts, symbol = paste0("BETA", i), spy_ret = spy,
             daily_ret = betas[i] * spy)))
    skill <- bind_rows(lapply(1:6, function(i)
      tibble(date = dts, symbol = paste0("SKILL", i), spy_ret = spy,
             daily_ret = 0.5 * spy + 0.0008 + i * 1e-5)))
    bind_rows(pure, skill) %>% mutate(daily_alpha = daily_ret - spy_ret)
  }
}

test_that("a pure-beta stock loses to a low-beta stock with real edge", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("score_formation"), "05_backtest.R not sourced")
  d <- synth()
  # The raw-excess comparison is still the point of this block, but it has
  # to be requested explicitly now -- the silent version of exactly this
  # call, made from three production paths, is the defect being fixed.
  raw  <- score_formation(d %>% select(date, symbol, daily_alpha),
                          require_beta = FALSE)
  neut <- score_formation(d)          # returns present -> beta-neutral
  skip_if(is.null(raw) || is.null(neut), "scoring returned NULL")

  winner <- function(s) s$symbol[which.max(s$score)]
  # The old rule crowns a name whose only property is market exposure.
  expect_true(grepl("^BETA", winner(raw)))
  # The new rule crowns one with an actual edge.
  expect_true(grepl("^SKILL", winner(neut)))
})

test_that("the residual strips out the market component", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("score_formation"), "05_backtest.R not sourced")
  d <- synth()
  neut <- score_formation(d)
  skip_if(is.null(neut), "scoring returned NULL")
  pb <- neut %>% filter(grepl("^BETA", symbol))
  # pure multiples of the market: annualised residual alpha is ~0 for each
  expect_true(all(abs(pb$ann_alpha) < 0.02))
})

test_that("supplying returns actually changes the ranking", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("score_formation"), "05_backtest.R not sourced")
  d <- synth()
  raw  <- score_formation(d %>% select(date, symbol, daily_alpha),
                          require_beta = FALSE) %>% arrange(symbol)
  neut <- score_formation(d) %>% arrange(symbol)
  expect_false(isTRUE(all.equal(raw$score, neut$score)))
})

# The one that would invalidate the backtest if it failed.
#
# An earlier version of this block could not fail. It built
#   b <- score_formation(bind_rows(half, future) %>% filter(date <= median(...)))
# where every `future` row has a date ABOVE that median, so the filter dropped
# all of them and `bind_rows(...) %>% filter(...)` reconstructed `half`
# exactly. It then asserted score_formation(half) == score_formation(half) --
# that a pure function is deterministic -- while reporting that it pinned the
# absence of lookahead. Rewritten 2026-12-03 to test the two properties that
# actually carry the guarantee.
#
# score_formation only ever sees the frame it is handed, so the protection is
# not inside it: it is the CALLER's window arithmetic. Both halves below are
# needed. The first shows the caller hands over a window that is strictly
# earlier than the holding period; the second shows that filtering is
# load-bearing, i.e. that leaking later rows into the window would in fact
# change the ranking.
test_that("the formation window the caller builds is strictly before the hold", {
  skip_if_not(pkgs_ok, pkgs_why)
  src  <- readLines(repo_path("R", "05_backtest.R"), warn = FALSE)
  code <- sub("#.*$", "", src)

  # Execute the real index expressions rather than eyeballing them. An
  # off-by-one -- `ix` in place of `ix - 1` -- silently moves the first day of
  # the holding period into the formation window. That is lookahead, and it
  # would change no other published number, so nothing else here would catch
  # it.
  #
  # Every site is checked, not one: the IC loop, the component loop, the
  # reversal sweep (which uses the loop variable `fdays`) and the equity book
  # each build their own window, and a fix applied to one is not a fix.
  fm_x <- unlist(regmatches(code, gregexpr(
    "dates\\[\\(ix - [A-Za-z_]+\\):\\(ix - 1\\)\\]", code)))
  fw_x <- unlist(regmatches(code, gregexpr(
    "dates\\[ix:min\\(ix \\+ HOLD_DAYS - 1, length\\(dates\\)\\)\\]", code)))
  # Four of each today. A site that stops matching is either renamed or newly
  # off-by-one, and both deserve a failure here rather than silent coverage
  # loss.
  expect_gte(length(fm_x), 4L)
  expect_gte(length(fw_x), 4L)

  # The off-by-one guard stated over the whole file: no formation window may be
  # built ending at `ix`. This is what fails if someone drops the `- 1`.
  bad <- unlist(regmatches(code, gregexpr(
    "dates\\[\\(ix - [A-Za-z_]+\\):ix\\]", code)))
  expect_length(bad, 0L)

  e <- new.env()
  e$dates <- as.Date("2025-01-01") + seq_len(400)
  e$FORMATION_DAYS <- 60L
  e$fdays <- 20L          # the reversal sweep's loop variable
  e$HOLD_DAYS <- 21L
  e$ix <- 200L
  fw <- eval(parse(text = fw_x[1]), envir = e)
  expect_gt(length(fw), 0L)

  for (xp in unique(fm_x)) {
    fm <- eval(parse(text = xp), envir = e)
    expect_gt(length(fm), 0L)
    # The whole property, in one line: nothing in the formation window is
    # dated on or after the first day of the holding period.
    expect_lt(max(fm), min(fw), label = paste("max formation date of", xp))
    expect_length(intersect(as.character(fm), as.character(fw)), 0L)
    # Adjacent, so the window is not quietly truncated either -- a gap would
    # be a different bug, not a safer one.
    expect_equal(as.numeric(min(fw) - max(fm)), 1)
  }
})

test_that("leaking later rows into the window would change the ranking", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("score_formation"), "05_backtest.R not sourced")
  d    <- synth()
  cut  <- median(unique(d$date))
  half <- d %>% filter(date <= cut)
  a    <- score_formation(half)
  skip_if(is.null(a), "scoring returned NULL")

  # The same window, scored twice: the function is deterministic. Asserted so
  # the comparison below cannot be explained by noise.
  expect_equal(score_formation(half)$score, a$score)

  # Now actually leak. The future rows are appended WITHOUT being filtered out
  # -- which is what the earlier version of this test believed it was doing --
  # and they invert the sign of every return, so a window that saw them would
  # rank the cross-section differently.
  future <- d %>% filter(date > cut) %>%
    mutate(daily_ret = daily_ret * -8, daily_alpha = daily_ret - spy_ret)
  expect_gt(nrow(future), 0L)
  leaked <- score_formation(bind_rows(half, future))
  skip_if(is.null(leaked), "scoring returned NULL on the leaked frame")

  # If this passed, later data could not reach the ranking by any route and the
  # caller's filtering would be decorative. It fails, which is why the window
  # arithmetic pinned above is the thing that keeps the backtest honest.
  # score_formation drops names that fail its own minimum-observation and
  # variance filters, and the leaked frame does not drop the same ones, so the
  # two are compared on the names they share rather than asserted identical.
  common <- intersect(a$symbol, leaked$symbol)
  expect_gt(length(common), 2L)
  sa <- a$score[match(common, a$symbol)]
  sl <- leaked$score[match(common, leaked$symbol)]
  # If this passed, later data could not reach the ranking by any route and
  # the caller's filtering would be decorative. It fails, which is why the
  # window arithmetic pinned above is the thing that keeps the backtest
  # honest.
  expect_false(isTRUE(all.equal(sa, sl)))
})

test_that("a frame with no returns is REFUSED, not scored on raw excess", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("score_formation"), "05_backtest.R not sourced")

  # This block used to assert the opposite -- that scoring "still works when
  # only daily_alpha is supplied" -- and that contract is precisely what let
  # the defect live. score_formation tested whether it had been handed
  # daily_ret and spy_ret and silently scored raw excess when it had not; all
  # three callers that read alpha_history dropped those columns, so the branch
  # was dead for every published number while this file's other blocks proved
  # the function COULD adjust when handed them. A capability test that cannot
  # fail, blessed by a test that required it to pass quietly.
  d <- synth() %>% select(date, symbol, daily_alpha)
  expect_error(score_formation(d), "daily_ret and spy_ret")

  # The escape hatch exists, but it has to be asked for by name, so no
  # production path can take it by accident.
  s <- score_formation(d, require_beta = FALSE)
  expect_false(is.null(s))
  expect_true(all(c("score", "symbol") %in% names(s)))
  expect_false(any(is.na(s$score)))

  # And the two modes must actually differ on a book with dispersed betas,
  # otherwise "strict" would be a label rather than a behaviour.
  full <- synth()
  strict <- score_formation(full)
  loose  <- score_formation(full %>% select(date, symbol, daily_alpha),
                            require_beta = FALSE)
  common <- intersect(strict$symbol, loose$symbol)
  expect_gt(length(common), 5L)
  expect_false(isTRUE(all.equal(
    strict$score[match(common, strict$symbol)],
    loose$score[match(common, loose$symbol)])))
})
