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
  pc <- repo_path("data", "backtest_equity.csv")
  skip_if_not(file.exists(pp) && file.exists(ps) && file.exists(pc),
              "inputs not generated yet")
  if (!exists("corporate_action"))
    suppressMessages(try(source(repo_path("R", "00_utils.R"), local = TRUE), silent = TRUE))
  skip_if_not(exists("corporate_action"), "00_utils.R not sourced")
  px <- read_csv(pp, show_col_types = FALSE)
  st <- read_csv(ps, show_col_types = FALSE)
  d  <- read_csv(pc, show_col_types = FALSE)
  skip_if(nrow(d) < 2, "too few rows")
  skip_if_not(all(c("symbol", "date", "daily_ret", "volume", "spy_ret") %in% names(px)),
              "price_history lacks the detector's inputs")
  skip_if_not("corporate_actions_neutralised" %in% names(st),
              "stats file predates the published count")

  # Re-run the detector over the same rows R/05_backtest.R counts and require
  # the count to match what the stats file published. The pipeline publishes
  # ca_in_window (R/05_backtest.R:1160) -- the hits inside the CURVE's own date
  # range -- and that is what lands in corporate_actions_neutralised (:1177),
  # so the reproduction has to carry the same date restriction, taken from the
  # shipped curve. Counting the whole price file against a window-restricted
  # number was an alarm that could not clear: measured today, 36289 of 143328
  # rows in data/price_history.csv (25.3%) sit outside the 2024-09-04..
  # 2026-11-25 curve window -- 36099 on the 189 trading days before the
  # composite comes online, and 190 on the one day after it, the 2026-11-27
  # bar the coverage trim drops. A vendor split artifact on any of those rows
  # would have made this reproduction exceed the published count and failed the
  # nightly with the pipeline behaving exactly as designed. The trailing-trim
  # case needs no separate filter: every trimmed day is later than the last
  # curve date, so the window excludes it already.
  #
  # The restriction is applied to the COUNT, not to the input, because
  # vol_ratio is a lag within each symbol: the first in-window bar takes its
  # prior volume from the last out-of-window one, exactly as the pipeline's
  # single pass over the whole file does. The one remaining difference is that
  # the pipeline counts after dropping rows with no spy_ret; measured today no
  # row in the file carries a daily_ret without a spy_ret, so that clause
  # removes nothing, but it is applied here so the two counts cannot diverge.
  #
  # This check replaces a bound of 0.25 on max|model_ret|, which was
  # unsalvageable in both directions: the leak it named (PRPL's +2010%, worth
  # about +9.8% in a ~39-name equal-weight book) sits BELOW the 12.1% this book
  # has genuinely moved on a 10.5% SPY day, so no single threshold can both
  # catch the artifact and survive the market.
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
  # price_history on a date INSIDE the curve window makes the reproduction 1
  # against a published 0 and fails here, so it arms itself the moment the
  # vendor restates one back in. The same injection on a date outside the
  # window leaves it green, which is the whole point of the restriction.
  reproduced <- px %>%
    select(symbol, date, daily_ret, spy_ret, volume) %>%
    arrange(symbol, date) %>%
    group_by(symbol) %>%
    mutate(vol_ratio = volume / lag(volume)) %>%
    ungroup()
  counted <- !is.na(reproduced$spy_ret) &
             reproduced$date >= min(d$date) & reproduced$date <= max(d$date)
  n_ca <- sum(corporate_action(reproduced$daily_ret, reproduced$vol_ratio) & counted,
              na.rm = TRUE)
  expect_equal(n_ca, unique(st$corporate_actions_neutralised)[[1]],
               label = "corporate-action bars reproduced from price_history")

  # Magnitude still gets a net, and on the residual rather than on the raw
  # return. That part of the reasoning holds: the raw series has genuinely
  # moved 12.1% in a day (max|model_ret| 0.1212 on 2025-04-09, a +10.5% SPY
  # day, measured on the shipped curve), which is MORE than the +9.8% artifact
  # this was written to catch, so no bound on the raw return separates the two.
  # Removing beta removes the market's share of that day: on the same book the
  # worst |resid| is 0.0408 (model) and 0.0578 (q5).
  #
  # What does NOT hold is that the residual separates a leak from the market.
  # The 0.085 that stood here was a live-market pin, and the replay that set it
  # was close to one observation. Replaying every book origin/main has shipped
  # (83 commits touching data/backtest_equity.csv) gives the worst |resid| by
  # construction era:
  #
  #                            books  end dates  worst |resid|
  #   composite (today's)        51       35       0.057893  (q5)
  #   single-calendar (earlier)  32       20       0.129710  (q5, book ending 2026-09-23)
  #
  # 0.085 was 1.47x the composite-era worst, and those 51 books move together:
  # consecutive nightlies share all but a day or two of a 560-day window, so
  # the binding number barely budges across all 51 (0.057437-0.057893 on q5,
  # 0.040828-0.041801 on model). 20 of the 83 breach 0.085, the worst of them
  # by 1.53x, and those breaches are ORDINARY market days rather than bad data:
  # the 0.1297 is q5 on 2024-12-26 against SPY at +0.007%, a purely
  # idiosyncratic day in a 39-name single-calendar book.
  #
  # Which says where the old margin came from. Averaging 63 calendars damps
  # exactly those days. Measured on the same market dates, single-calendar ->
  # composite: 2024-12-06 0.0918 -> 0.0578 (1.6x), 2024-12-19 0.117 -> 0.0505
  # (2.3x), 2024-12-26 0.130 -> 0.0437 (3.0x). The residual did not separate a
  # leak from the market; the construction did, and a construction change takes
  # that margin back with it.
  #
  # So this is a ceiling, and it says so rather than claiming to be a detector.
  # 0.25 is 1.93x the worst of all 83 and 4.3x today's (0.0578 q5, 0.0408
  # model). It is NOT the 0.25 the paragraph above rejects: that one bounded
  # max|model_ret|, the RAW return, where a SPY crash spends the allowance.
  # Removing beta is what makes the same number safe here. It fires on the
  # artifact at full size (a raw +2010% bar on one of 39 equal-weighted names
  # is 0.515 of the book: |resid| 0.52) and on a scale or column mix-up
  # (returns written as percent: 11.99; model_cum used as model_ret: 2.28).
  #
  # What it does not catch, stated rather than buried: the +9.8% partial leak.
  # Injected into each of the 560 days of the shipped book in turn it lands
  # between 0.0578 and 0.1558 (q5) and 0.0639 and 0.1388 (model) -- under 0.25
  # on every day, and overlapping the 0.058-0.130 the honest book has already
  # produced, so no threshold on this series separates the two either. Nor does
  # the count check above cover it: that proves the detector was APPLIED, and a
  # leak is by definition a bar the detector did not match, so it would read
  # 0 == 0 and stay silent. Widening that coverage belongs in the signature
  # test in R/00_utils.R and in test-corporate-actions.R, where the price and
  # volume a split actually moves still exist; by the time 63 calendars have
  # been averaged into one column the information is gone. A tight bound here
  # does not recover it, it only buys a false failure -- and because unit tests
  # run BEFORE the pipeline (.github/workflows/daily-update.yml runs "Run unit
  # tests" immediately before "Run data pipeline"), a false failure commits the
  # night's data first and then blocks every later run until a human edits this
  # line.
  #
  # A dimensionless bound was measured and rejected, which is why this one is
  # absolute even though the gap bound further down this file is not.
  # max|resid|/sd(resid) does track its own driver, but it buys no headroom
  # here: per book it ran 4.12-7.77 over the 83 (today 4.15 q5, 3.97 model),
  # and catching the +9.8% leak needs it near 6 -- at 6 the model series is
  # caught on every day of the shipped book and q5 on 84.5% of days -- while 24
  # of the 83 books sit at or above 6. That is the same failure being fixed
  # here. And scale invariance blinds the ratio to the one class an absolute
  # bound sees for free: returns written as percent move max|resid| from 0.041
  # to 11.99 but move the ratio only from 3.97 to 7.10.
  skip_if_not(all(c("model_ret", "q5_ret", "spy_ret") %in% names(d)), "curve columns absent")
  for (ser in c("model", "q5")) {
    b <- st$beta[st$series == ser]
    skip_if(length(b) != 1 || is.na(b), paste("no published beta for", ser))
    resid <- d[[paste0(ser, "_ret")]] - b * d$spy_ret
    fin   <- resid[is.finite(resid)]
    # max(abs(x), na.rm = TRUE) on an all-NA vector is -Inf, which clears every
    # upper bound, so without this guard the bound below would record coverage
    # of a column carrying no data at all. A published return column that is
    # empty is a defect in the curve, not a missing dependency, so these FAIL
    # rather than skip. Measured today: 560 of 560 rows finite in all three
    # columns, residual sd 0.0103 (model) and 0.0139 (q5).
    expect_gte(length(fin), 0.9 * nrow(d),
               label = paste(ser, "finite residual days"))
    expect_gt(stats::sd(fin), 0, label = paste(ser, "residual dispersion"))
    expect_lt(max(abs(fin)), 0.25,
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
    # because its calendars are spread 2.3 times wider — sd 0.1085 against
    # 0.0468 on the shipped sweep, a ratio that ran 2.18-2.69 over the 51
    # composite-era books. (An earlier version of this comment said five times
    # wider; no shipped sweep has ever shown that.) Over those 51 books the q5
    # gap ran 59.0%-82.3% of 0.006, peaking at 0.004939 on the book ending
    # 2026-10-29 — 1.21x from a hard failure. And the trip needs no change of
    # regime: the 0.004893 peak before it landed at calendar sd 0.1047, BELOW
    # today's 0.1085, so the gap moves on its own at constant dispersion.
    # Dividing by sd makes the bound track the thing that drives it: |gap|/sd
    # ran 0.0006-0.0617 across all three series over those 51 books, so 0.25
    # keeps 4.05x on the worst observed instead of 1.21x. It still catches what
    # the absolute bound was written for, because an annualisation or compounding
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
