# The equity curve is the one output a non-quant reads as "would this have made
# money", so an error here misleads more directly than a wrong IC. These tests
# cover the arithmetic offline plus the shape of the shipped file.

pkgs_ok  <- have_pkgs("dplyr", "readr", "tibble")
pkgs_why <- missing_pkgs("dplyr", "readr", "tibble")

if (pkgs_ok) {
  suppressMessages({ library(dplyr); library(readr); library(tibble) })

  bt_deps <- have_pkgs("tidyr", "glue")
  if (bt_deps) {
    SOURCED_BY_MASTER <- TRUE
    suppressMessages(try(source(repo_path("R", "05_backtest.R"), local = TRUE), silent = TRUE))
  }
}

test_that("equity_stats recovers known values from a constructed series", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("equity_stats"), "05_backtest.R not sourced")
  # 252 days of exactly +0.1%/day against a flat benchmark.
  r <- rep(0.001, 252); b <- rep(0, 252)
  s <- equity_stats(r, b)
  expect_equal(s$total_return, 1.001^252 - 1, tolerance = 1e-10)
  expect_equal(s$cagr,         1.001^252 - 1, tolerance = 1e-8)
  expect_equal(s$vol, 0, tolerance = 1e-12)
  expect_equal(s$max_drawdown, 0, tolerance = 1e-12)   # monotone rise never draws down
  expect_equal(s$days, 252)
})

test_that("beta is 1 against itself and 2 for a doubled series", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("equity_stats"), "05_backtest.R not sourced")
  set.seed(42)
  b <- rnorm(300, 0.0004, 0.01)
  expect_equal(equity_stats(b, b)$beta,     1, tolerance = 1e-10)
  expect_equal(equity_stats(2 * b, b)$beta, 2, tolerance = 1e-10)
})

test_that("drawdown is measured peak-to-trough, not from the start", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("equity_stats"), "05_backtest.R not sourced")
  # up 10%, down 50%, up 10% -> worst drawdown is the -50% leg
  s <- equity_stats(c(0.10, -0.50, 0.10), c(0, 0, 0))
  expect_equal(s$max_drawdown, -0.5, tolerance = 1e-12)
})

test_that("equity_stats declines to guess on too little data", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("equity_stats"), "05_backtest.R not sourced")
  expect_null(equity_stats(c(0.01), c(0.01)))
  expect_null(equity_stats(numeric(0), numeric(0)))
})

# ── shipped file shape ────────────────────────────────────────────────────
test_that("backtest_equity.csv is internally consistent", {
  skip_if_not(pkgs_ok, pkgs_why)
  p <- repo_path("data", "backtest_equity.csv")
  skip_if_not(file.exists(p), "equity curve not generated yet")
  d <- read_csv(p, show_col_types = FALSE)
  expect_true(all(c("date","model_ret","q5_ret","spy_ret",
                    "model_cum","q5_cum","spy_cum","rel_cum",
                    "model_dd","spy_dd") %in% names(d)))
  skip_if(nrow(d) < 2, "too few rows")

  # A duplicated date would mean two tranches compounding the same day twice.
  expect_equal(anyDuplicated(d$date), 0)
  expect_false(is.unsorted(d$date))

  # The cumulative columns must actually be the compounded returns.
  expect_equal(d$model_cum, cumprod(1 + d$model_ret), tolerance = 1e-9)
  expect_equal(d$spy_cum,   cumprod(1 + d$spy_ret),   tolerance = 1e-9)
  expect_equal(d$rel_cum,   d$model_cum / d$spy_cum,  tolerance = 1e-9)
  expect_equal(d$univ_cum,  cumprod(1 + d$univ_ret),  tolerance = 1e-9)

  # Drawdown is non-positive and bottoms out no lower than -100%.
  expect_true(all(d$model_dd <= 1e-12))
  expect_true(all(d$model_dd >= -1))
})

test_that("the split guard was actually applied to the shipped curve", {
  skip_if_not(pkgs_ok, pkgs_why)
  pp <- repo_path("data", "price_history.csv")
  ps <- repo_path("data", "backtest_equity_stats.csv")
  skip_if_not(file.exists(pp) && file.exists(ps), "inputs not generated yet")
  if (!exists("corporate_action"))
    suppressMessages(try(source(repo_path("R", "00_utils.R"), local = TRUE), silent = TRUE))
  skip_if_not(exists("corporate_action"), "00_utils.R not sourced")
  px <- read_csv(pp, show_col_types = FALSE)
  st <- read_csv(ps, show_col_types = FALSE)
  skip_if_not(all(c("symbol", "date", "daily_ret", "volume") %in% names(px)),
              "price_history lacks the detector's inputs")
  skip_if_not("corporate_actions_neutralised" %in% names(st),
              "stats file predates the published count")

  # Re-run the detector exactly as R/05_backtest.R does and require the count to
  # match what the stats file published. This replaces a bound of 0.25 on
  # max|model_ret|, which was unsalvageable in both directions: the leak it
  # named (PRPL's +2010%, worth about +9.8% in a ~39-name equal-weight book)
  # sits BELOW the 12.1% this book has genuinely moved on a 10.5% SPY day, so
  # no single threshold can both catch the artifact and survive the market.
  # At 0.25 it caught nothing -- 48.5% of its allowance was spent by ordinary
  # market data -- while a SPY day near -19.7% (beta 1.27) would have failed it.
  # And because unit tests run BEFORE the pipeline, that bar would be committed
  # first and then fail every later nightly until it aged out of the window.
  # Count equality is arithmetic on a deterministic function, so it cannot go
  # stale, and it tests the one thing nothing else did: that the detector was
  # applied to the published curve at all. The detector's own logic is covered
  # by test-corporate-actions.R, which never touches the shipped file.
  #
  # Stated plainly: on the current book this is 0 == 0, because Yahoo withdrew
  # the PRPL and BRCC bars and corporate_actions_neutralised is 0. A true but
  # uninformative equality is worth recording as such rather than counted as
  # coverage. It is not inert, though -- injecting a reverse split into
  # price_history makes the reproduction 1 against a published 0 and fails
  # here, so it arms itself the moment the vendor restates one back in.
  reproduced <- px %>%
    select(symbol, date, daily_ret, volume) %>%
    arrange(symbol, date) %>%
    group_by(symbol) %>%
    mutate(vol_ratio = volume / lag(volume)) %>%
    ungroup()
  n_ca <- sum(corporate_action(reproduced$daily_ret, reproduced$vol_ratio), na.rm = TRUE)
  expect_equal(n_ca, unique(st$corporate_actions_neutralised)[[1]],
               label = "corporate-action bars reproduced from price_history")

  # Magnitude still gets a net, but in the dimension where a leak separates
  # from the market. A leaked split is purely idiosyncratic, so it lands whole
  # in the residual, while a crash is a BETA move the residual removes. Both
  # directions were measured by mutating the shipped book:
  #
  #                        max|ret| vs 0.25      max|resid| vs 0.085
  #   SPY -21% crash day   0.2661  FAILS         0.0408  passes (48%)
  #   leaked +9.8% bar     0.1212  passes        0.0855  FAILS
  #
  # The old bound was wrong in both directions at once -- it failed on a crash
  # that broke nothing and passed the artifact it was written for, because the
  # +9.8% PRPL signature in a ~39-name book sits BELOW the 12.1% this book has
  # genuinely moved on a 10.5% SPY day. No threshold on the raw return can
  # separate those two, which is why this one is on the residual instead.
  #
  # Detection here is partial and the margin is deliberately lopsided. 0.085 is
  # 1.47x the worst idiosyncratic day over 54 shipped books (0.0578 on q5,
  # 0.0408 on model), and a +9.8% leak clears it only when the day's own
  # residual is not strongly adverse -- the mutation above landed at 0.0855
  # against 0.085 because that day was already -0.0125. A leak coinciding with
  # a bad idiosyncratic day would be missed. That trade is on purpose: because
  # unit tests run BEFORE the pipeline, a false failure commits the data and
  # then blocks every later nightly until a human edits this line, while a
  # missed leak is caught by the count check above as soon as the vendor
  # restates. Headroom is worth more than the last of the detection.
  pc <- repo_path("data", "backtest_equity.csv")
  skip_if_not(file.exists(pc), "equity curve not generated yet")
  d <- read_csv(pc, show_col_types = FALSE)
  skip_if(nrow(d) < 2, "too few rows")
  skip_if_not(all(c("model_ret", "q5_ret", "spy_ret") %in% names(d)), "curve columns absent")
  for (ser in c("model", "q5")) {
    b <- st$beta[st$series == ser]
    skip_if(length(b) != 1 || is.na(b), paste("no published beta for", ser))
    resid <- d[[paste0(ser, "_ret")]] - b * d$spy_ret
    expect_lt(max(abs(resid), na.rm = TRUE), 0.085,
              label = paste(ser, "worst market-neutral daily move"))
  }
})

test_that("stats file carries all three series and agrees with the curve", {
  skip_if_not(pkgs_ok, pkgs_why)
  ps <- repo_path("data", "backtest_equity_stats.csv")
  pc <- repo_path("data", "backtest_equity.csv")
  skip_if_not(file.exists(ps) && file.exists(pc), "equity stats not generated yet")
  s <- read_csv(ps, show_col_types = FALSE)
  d <- read_csv(pc, show_col_types = FALSE)
  # "univ" is the no-signal control: the same 195 names equal-weighted with no
  # ranking. Without it the tab credits the model for its universe's
  # survivorship bias, which is worth about 7pp a year on its own.
  expect_setequal(s$series, c("model", "q5", "univ", "spy"))
  expect_true(all(c("cagr","beta","max_drawdown","excess_cagr") %in% names(s)))

  # The benchmark is its own benchmark, so its beta is exactly 1 and its
  # excess return exactly 0 — a cheap check that the rows are not transposed.
  spy <- s[s$series == "spy", ]
  expect_equal(spy$beta[1], 1, tolerance = 1e-8)
  expect_equal(spy$excess_cagr[1], 0, tolerance = 1e-10)

  mdl <- s[s$series == "model", ]
  expect_equal(mdl$total_return[1], tail(d$model_cum, 1) - 1, tolerance = 1e-8)
})


# The block above sources R/05_backtest.R inside try(silent = TRUE), and the
# blocks below used to gate their whole contents on exists(). That combination
# is how a module that fails to load deletes its own tests: an unregistered
# test_that is not reported as a skip, it is simply ABSENT, so the suite goes
# green having run none of them. The guards now sit inside each test, where a
# missing symbol shows up as a skip you can count -- and this converts the one
# case that should never happen, the module failing to load where its
# dependencies are all installed, into a single visible failure.
test_that("R/05_backtest.R sourced, so the tests below are not silently absent", {
  skip_if_not(have_pkgs("dplyr", "readr", "tibble", "tidyr", "glue"),
              "backtest dependencies absent on this machine")
  for (sym in c("equity_stats", "corporate_action", "tranche_returns",
                "run_equity_curve"))
    expect_true(exists(sym),
                info = paste(sym, "missing: R/05_backtest.R did not source"))
})


# ── corporate-action detection ──────────────────────────────────────────────
# An earlier version used a plain |return| >= 50% threshold. It deleted 13 bars
# inside the curve window, none of which was a corporate action — they were
# genuine small-cap catalysts — while the two real reverse splits it was
# written for (PRPL, BRCC) sat outside the window entirely. The signature test
# replaced it: a k:1 reverse split multiplies price by k and divides share
# volume by k, so the two move in OPPOSITE directions. No news event does that.
test_that("real reverse splits are detected by price up on collapsing volume", {
  skip_if_not(exists("corporate_action"), "R/05_backtest.R not sourced")
  # PRPL 2026-07-20 and BRCC 2026-08-25, the two actual artifacts
  expect_true(corporate_action(20.103, 0.099))
  expect_true(corporate_action(8.716,  0.509))
})

test_that("genuine catalysts are left alone", {
  skip_if_not(exists("corporate_action"), "R/05_backtest.R not sourced")
  # every real mover in the dataset came with volume UP several fold
  expect_false(corporate_action(1.606,  5.635))   # SANA, clinical data
  expect_false(corporate_action(1.364,  139.39))  # OLMA
  expect_false(corporate_action(0.723,  6.897))   # FSLY
  expect_false(corporate_action(0.580,  2.836))   # RGTI
  expect_false(corporate_action(-0.627, 11.126))  # TDUP
})

test_that("a forward split is caught by its mirror signature", {
  skip_if_not(exists("corporate_action"), "R/05_backtest.R not sourced")
  # price halves, volume doubles: the logs cancel
  expect_true(corporate_action(-0.543, 2.351))    # IESC
  expect_true(corporate_action(-0.5,   2.0))      # exact 2:1
})

test_that("ordinary days and missing volume never trip the detector", {
  skip_if_not(exists("corporate_action"), "R/05_backtest.R not sourced")
  expect_false(corporate_action(0.02, 1.1))
  expect_false(corporate_action(0.4,  0.5))       # below the move floor
  expect_false(corporate_action(0.8,  NA_real_))
  expect_false(corporate_action(NA_real_, 0.1))
  expect_false(corporate_action(0.8,  0))         # zero prior volume
})

# ── buy and hold, not silent daily rebalancing ──────────────────────────────
test_that("a tranche holds its basket rather than rebalancing every day", {
  skip_if_not(exists("tranche_returns"), "R/05_backtest.R not sourced")
  skip_if_not(have_pkgs("tidyr"), "tidyr not installed")
  # One name compounds up, the other down. Buy-and-hold lets the winner grow
  # into a larger share of the book; averaging daily returns instead would
  # silently sell the winner and buy the loser every single day.
  d <- as.Date("2024-01-01") + 0:9
  fw <- tibble::tibble(
    date      = rep(d, 2),
    symbol    = rep(c("UP", "DN"), each = 10),
    daily_ret = c(rep(0.05, 10), rep(-0.05, 10))
  )
  got <- tranche_returns(fw, c("UP", "DN"))
  expect_equal(nrow(got), 10)
  expect_equal(got$n[1], 2)

  # Buy-and-hold terminal value of an equal-weighted pair
  expect_equal(prod(1 + got$ret),
               (1.05^10 + 0.95^10) / 2, tolerance = 1e-10)
  # Daily rebalancing would give exactly (1 + mean(0.05, -0.05))^10 = 1.
  expect_true(abs(prod(1 + got$ret) - 1) > 0.01)
})

test_that("a day a held name is missing does not silently drop the day", {
  skip_if_not(exists("tranche_returns"), "R/05_backtest.R not sourced")
  skip_if_not(have_pkgs("tidyr"), "tidyr not installed")
  d <- as.Date("2024-01-01") + 0:4
  fw <- tibble::tibble(
    date      = c(d, d[-3]),
    symbol    = c(rep("A", 5), rep("B", 4)),
    daily_ret = c(rep(0.01, 5), rep(0.02, 4))
  )
  got <- tranche_returns(fw, c("A", "B"))
  expect_equal(nrow(got), 5)          # all five dates survive
  expect_false(any(is.na(got$ret)))
})

# ...but surviving is not the same as being right. The 0-fill is a HOLD, not
# an exclusion: a missing cell freezes that position at its last value, so a
# day where most of the book has no price reads as flat rather than as
# unknown. That is why run_equity_curve trims thin trailing days before they
# ever reach this function.
test_that("a missing cell freezes the position rather than excluding it", {
  skip_if_not(have_pkgs("tidyr"), "tidyr not installed")
  skip_if_not(exists("tranche_returns"), "05_backtest.R not sourced")
  d <- as.Date("2024-01-01") + 0:1
  fw <- tibble::tibble(
    date      = c(d, d[1]),           # B has no row on day 2
    symbol    = c("A", "A", "B"),
    daily_ret = c(0.00, 0.10, 0.00)
  )
  got <- tranche_returns(fw, c("A", "B"))
  # A gained 10% and B was frozen, so the book reads +5% — diluted, not +10%.
  expect_equal(got$ret[2], 0.05, tolerance = 1e-12)
})

# ── the honesty controls ────────────────────────────────────────────────────
# These exist because an adversarial review found the tab was crediting the
# model for two things it had not earned: the survivorship bias in its own
# ticker list, and a t-statistic computed as though every day of a 63-day hold
# were a fresh independent observation.
pkgs_ok2  <- have_pkgs("dplyr", "readr")
pkgs_why2 <- missing_pkgs("dplyr", "readr")

test_that("the no-signal universe baseline is present and independent of the model", {
  skip_if_not(pkgs_ok2, pkgs_why2)
  ps <- repo_path("data", "backtest_equity_stats.csv")
  pc <- repo_path("data", "backtest_equity.csv")
  skip_if_not(file.exists(ps) && file.exists(pc), "equity stats not generated yet")
  s <- read_csv(ps, show_col_types = FALSE)
  d <- read_csv(pc, show_col_types = FALSE)
  expect_true("univ" %in% s$series)
  expect_true(all(c("univ_ret", "univ_cum") %in% names(d)))
  # It must not simply track the model — it is a different portfolio.
  expect_false(isTRUE(all.equal(d$univ_ret, d$model_ret)))
  u <- s[s$series == "univ", ]
  expect_equal(u$total_return[1], tail(d$univ_cum, 1) - 1, tolerance = 1e-8)
})

# The curve used to end on 2026-09-22, a day carrying 35 of 194 symbols
# because the pull was still landing. Every absent name was marked flat.
test_that("the curve does not end on a day most of the universe is missing", {
  skip_if_not(pkgs_ok2, pkgs_why2)
  pp <- repo_path("data", "price_history.csv")
  ps <- repo_path("data", "backtest_equity_stats.csv")
  skip_if_not(file.exists(pp) && file.exists(ps), "not generated yet")
  px <- read_csv(pp, col_select = c(symbol, date, daily_ret),
                 show_col_types = FALSE) %>% filter(!is.na(daily_ret))
  cov <- px %>% count(date, name = "n_sym")
  ref <- stats::median(cov$n_sym)
  end <- as.Date(read_csv(ps, show_col_types = FALSE)$end_date[1])
  n_end <- cov$n_sym[cov$date == end]
  skip_if(length(n_end) != 1, "end date not present in price history")
  expect_gte(n_end, 0.80 * ref)
})

test_that("significance is measured per rebalance, not per day", {
  skip_if_not(pkgs_ok2, pkgs_why2)
  ps <- repo_path("data", "backtest_equity_stats.csv")
  skip_if_not(file.exists(ps), "equity stats not generated yet")
  s <- read_csv(ps, show_col_types = FALSE)
  expect_true(all(c("excess_t_tranche", "n_decisions") %in% names(s)))
  m <- s[s$series == "model", ]
  # ~10 rebalances over 2.5 years, not 623 daily observations
  expect_true(m$n_decisions[1] >= 2 && m$n_decisions[1] <= 40)
  expect_true(m$n_decisions[1] < m$days[1] / 10)
  expect_false(is.na(m$excess_t_tranche[1]))
})


# ── the overlapping composite ───────────────────────────────────────────────
# A single rebalance calendar has to start somewhere, and because the price
# window rolls, one week of new data redrew every basket boundary: the bottom
# quintile went 25.3% -> 39.3%/yr and the top-minus-bottom spread flipped from
# +10.1pp to -5.4pp. Sweeping all 63 start days put that spread between -10.3pp
# and +41.6pp. The curve now holds every calendar at once, and the sweep is
# published so the sensitivity is visible rather than drawn from blindly.
pkgs_ok3  <- have_pkgs("dplyr", "readr")
pkgs_why3 <- missing_pkgs("dplyr", "readr")

if (pkgs_ok3) {
  suppressMessages({ library(dplyr); library(readr) })
}

test_that("the calendar sweep is published and complete", {
  skip_if_not(pkgs_ok3, pkgs_why3)
  p <- repo_path("data", "backtest_phase_sweep.csv")
  skip_if_not(file.exists(p), "phase sweep not generated yet")
  d <- read_csv(p, show_col_types = FALSE)
  expect_true(all(c("phase","n_tranches","days","top","bottom","univ","spy",
                    "spread","edge_vs_univ","excess") %in% names(d)))
  expect_gt(nrow(d), 1)
  expect_equal(anyDuplicated(d$phase), 0)
  # Each calendar must cover the SAME dates, or the spread measures different
  # windows as much as different calendars.
  expect_equal(length(unique(d$days)), 1)
  expect_equal(d$spread, d$top - d$bottom, tolerance = 1e-12)
})

test_that("the headline is the average of the calendars, not one of them", {
  skip_if_not(pkgs_ok3, pkgs_why3)
  ps <- repo_path("data", "backtest_equity_stats.csv")
  pw <- repo_path("data", "backtest_phase_sweep.csv")
  skip_if_not(file.exists(ps) && file.exists(pw), "not generated yet")
  s <- read_csv(ps, show_col_types = FALSE)
  w <- read_csv(pw, show_col_types = FALSE)
  skip_if(nrow(w) < 2, "too few calendars")
  for (ser in c("model", "q5", "univ")) {
    col <- c(model = "top", q5 = "bottom", univ = "univ")[[ser]]
    got <- s$cagr[s$series == ser]
    # The composite averages daily returns across calendars, so it is not
    # identical to the mean of the per-calendar CAGRs — but it must sit
    # inside their range, and close to their centre.
    expect_gte(got, min(w[[col]]), label = paste(ser, "below every calendar"))
    expect_lte(got, max(w[[col]]), label = paste(ser, "above every calendar"))
    # Scaled to the calendars' own spread, not absolute. The gap between a
    # composite built by averaging daily returns and the mean of the
    # per-calendar CAGRs is a Jensen term: it exists because compounding and
    # averaging do not commute, and its size is set by how far the calendars
    # disagree — a market quantity. One absolute bound therefore cannot serve
    # all three series. 0.006 was reasoned about the model series, whose gap is
    # 0.0020 (34% of it), and then inherited by q5, whose gap is 0.0041 (69%)
    # because its calendars are spread five times wider. Over the 54 shipped
    # books from 2026-10-01 the q5 gap ran 59%-81.5% of 0.006, peaking at
    # 0.004893 on 2026-10-17 — 1.23x from a hard failure. And the trip needs no
    # change of regime: that peak happened at calendar sd 0.1047, BELOW today's
    # 0.1085, so the gap moves on its own at constant dispersion. Dividing by
    # sd makes the bound track the thing that drives it: |gap|/sd ran
    # 0.0006-0.0617 across all three series over those 54 books, so 0.25 keeps
    # 4.1x on the worst observed instead of 1.23x. It still catches what the
    # absolute bound was written for, because an annualisation or compounding
    # mismatch is an error proportional to the CAGR (tenths) rather than to the
    # calendar spread (hundredths) — the mutation tests in this file's history
    # confirm it fails on exactly those. The range check above stays as the
    # coarse net; this is the tight one.
    sdc <- sd(w[[col]])
    skip_if(!is.finite(sdc) || sdc <= 0, paste(ser, "calendars carry no spread"))
    expect_lt(abs(got - mean(w[[col]])) / sdc, 0.25,
              label = paste(ser, "composite far from the calendar mean, in sd units"))
  }
})

test_that("every date in the curve has all calendars live", {
  skip_if_not(pkgs_ok3, pkgs_why3)
  p <- repo_path("data", "backtest_equity.csv")
  pw <- repo_path("data", "backtest_phase_sweep.csv")
  skip_if_not(file.exists(p) && file.exists(pw), "not generated yet")
  d <- read_csv(p, show_col_types = FALSE)
  skip_if(!"n_books" %in% names(d), "pre-composite curve")
  w <- read_csv(pw, show_col_types = FALSE)
  # A date averaging fewer books is noisier by construction and would make
  # the start of the curve look more volatile than the strategy is.
  expect_equal(unique(d$n_books), nrow(w))
})

test_that("averaging calendars does not inflate the independent sample", {
  skip_if_not(pkgs_ok3, pkgs_why3)
  ps <- repo_path("data", "backtest_equity_stats.csv")
  pc <- repo_path("data", "backtest_equity.csv")
  skip_if_not(file.exists(ps) && file.exists(pc), "not generated yet")
  s <- read_csv(ps, show_col_types = FALSE)
  d <- read_csv(pc, show_col_types = FALSE)
  skip_if(!"block" %in% names(d), "pre-composite curve")
  n_dec <- s$n_decisions[s$series == "model"]
  # 63 overlapping calendars are not 63x the evidence: on any day 62/63 of
  # the book is yesterday's. The independent unit is still one holding
  # period, so n_decisions counts whole 63-day blocks, not days or calendars.
  whole <- d %>% count(block) %>% filter(n == 63) %>% nrow()
  expect_equal(n_dec, whole)
  expect_lt(n_dec, nrow(d) / 50)        # nowhere near one per day
  n_cal <- nrow(read_csv(repo_path("data", "backtest_phase_sweep.csv"),
                         show_col_types = FALSE))
  expect_lt(n_dec, n_cal)               # nor one per calendar
})

test_that("the calendar spread is reported, and not as a confidence interval", {
  skip_if_not(pkgs_ok3, pkgs_why3)
  ps <- repo_path("data", "backtest_equity_stats.csv")
  pw <- repo_path("data", "backtest_phase_sweep.csv")
  skip_if_not(file.exists(ps) && file.exists(pw), "not generated yet")
  s <- read_csv(ps, show_col_types = FALSE); w <- read_csv(pw, show_col_types = FALSE)
  skip_if(!"phase_spread_min" %in% names(s), "pre-composite stats")
  expect_equal(s$phase_model_cagr_min[1], min(w$top), tolerance = 1e-12)
  expect_equal(s$phase_model_cagr_max[1], max(w$top), tolerance = 1e-12)
  expect_equal(s$phase_spread_med[1], median(w$spread), tolerance = 1e-12)
  expect_equal(s$phase_top_beats_bottom[1], mean(w$spread > 0), tolerance = 1e-12)
  expect_equal(s$phases[1], nrow(w))
})
