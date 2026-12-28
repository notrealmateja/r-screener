# =============================================================================
# MODULE 2 — PRICE, MOMENTUM, TECHNICALS & ALPHA CALCULATION
#
# Alpha philosophy:
#   Each run computes every stock's daily excess return vs SPY across the full
#   1-year price pull and rebuilds data/alpha_history.csv from it, preserving
#   any rows already recorded live.  Confidence scales with the number of
#   observations behind the estimate: 20 days is a rough signal, 63 days (one
#   quarter) makes the information ratio statistically meaningful, 252 days is
#   robust.  Every metric feeding Module 4 is weighted by that count.
#
#   History is rebuilt rather than appended one row at a time so that a newly
#   added ticker is weighted on the same evidence as a long-tracked one, and so
#   a missed or failed run backfills itself on the next successful run.
#
# Key alpha metrics produced
#   daily_alpha       — today's excess return vs SPY
#   beta              — 252-day rolling market sensitivity
#   jensen_alpha_ann  — annualized Jensen's alpha (CAPM-adjusted)
#   info_ratio        — annualised alpha / tracking-error (consistency)
#   alpha_hit_rate    — % of days stock beat SPY (over available history)
#   alpha_30d / 63d   — cumulative alpha over recent windows
#   confidence_weight — scales 0→1 as days_scored grows to 63
# =============================================================================
library(tidyquant); library(dplyr); library(tidyr)
library(TTR); library(readr); library(glue); library(lubridate)

# How far back to pull prices.  This sets how much alpha history exists, which
# in turn sets how many independent rebalances the backtest gets.  At the
# windows R/05_backtest.R actually uses — FORMATION_DAYS 126, HOLD_DAYS 63,
# rebalancing every REBAL_DAYS 21 — three years of history yields ~28
# rebalances in the IC test and 8 non-overlapping holding periods in the equity
# curve.  (This comment described a 63-day formation and a 21-day hold, which
# is the retired configuration; 21 is the rebalance cadence, not the horizon.)
# Statistical power scales with the square root of that count, so the longer
# window is what makes the validation worth running at all.
PRICE_LOOKBACK_DAYS <- 1095   # ~3 calendar years

# Every path in this module resolves against the repository root through
# repo_file() in R/00_utils.R, never against the working directory. That file
# has to be found before it can be used, so it is found the way repo_file()
# finds the root: the nearest R/00_utils.R at or above the working directory.
# It also supplies corporate_action(), merge_history() and
# write_history_or_keep().
if (!exists("repo_file", mode = "function")) local({
  d <- normalizePath(".", winslash = "/")
  while (!file.exists(file.path(d, "R", "00_utils.R")) && dirname(d) != d) d <- dirname(d)
  if (!file.exists(file.path(d, "R", "00_utils.R")))
    stop("not inside an EdgeScreener checkout: no R/00_utils.R at or above ",
         getwd(), call. = FALSE)
  source(file.path(d, "R", "00_utils.R"))
})

# The most recent US equity session that has FINISHED, as at `now_utc`.
#
# A session dated D closes at 20:00 UTC under EDT and 21:00 UTC under EST, so a
# bar dated D is final once it is 21:15 UTC on D; before that, D is the session
# in progress and the vendor serves it as a partial bar. Using a fixed UTC
# cutoff is correct in both DST regimes and needs no timezone database.
#
# Weekends and holidays need no special case here: this only decides how far
# the fetch window may reach, and the vendor simply returns no bar for a day
# the market was shut.
last_finished_session <- function(now_utc) {
  now_utc <- as.POSIXct(now_utc, tz = "UTC")
  d <- as.Date(now_utc, tz = "UTC")
  if (now_utc >= as.POSIXct(paste(format(d), "21:15:00"), tz = "UTC")) d else d - 1
}

# Sessions the benchmark reached that the ticker universe did not.
#
# SPY trades every session, so the dates in its own bars ARE the market
# calendar for whatever window was pulled -- no holiday table to maintain and
# none to fall out of sync. A session SPY has and no ticker does is a real gap
# in the pull; a session SPY lacks too is a market closure, and returning
# nothing for it is the correct answer rather than something to warn about.
sessions_behind <- function(newest, benchmark_days) {
  if (length(benchmark_days) == 0) return(as.Date(character(0)))
  benchmark_days <- sort(unique(as.Date(benchmark_days)))
  if (length(newest) == 0 || !is.finite(as.numeric(newest)))
    return(benchmark_days)
  benchmark_days[benchmark_days > as.Date(newest)]
}
# Trailing window for the alpha statistics that drive the score. Full history
# left the ranking frozen; see the note in the summarize block below.
ALPHA_WINDOW        <- 126    # ~6 months of trading days
HISTORY_KEEP_DAYS   <- 1120   # slightly beyond the pull so nothing is truncated

# Guard a TTR call: a series that is too short (or otherwise unusable) returns
# an all-NA column instead of aborting the whole pipeline.  At file scope so it
# is unit-testable.
safe_calc <- function(expr, n) {
  out <- tryCatch(suppressWarnings(expr), error = function(e) NULL)
  if (is.null(out) || length(out) != n) rep(NA_real_, n) else as.numeric(out)
}

run_module2 <- function(tickers = NULL) {
  message("\n=== MODULE 2: MOMENTUM, TECHNICALS & ALPHA ===\n")

  # Find the checkout before the price pull, not after it. When tickers are
  # passed in, nothing below touches a file until the pull is done, so
  # outside a checkout this would download three years of prices for the
  # whole universe and only then find it has nowhere to write them.
  find_repo_root()

  if (is.null(tickers)) {
    fund   <- read_csv(repo_file("data/fundamentals_scored.csv"), show_col_types = FALSE)
    tickers <- fund$symbol
  }
  tickers <- unique(tickers)

  # ── 1. Fetch prices (tickers + SPY benchmark) ──────────────────────────────
  all_syms <- unique(c(tickers, "SPY"))
  message(glue("Pulling 1-year prices for {length(tickers)} stocks + SPY benchmark..."))

  # tq_get's `to` is EXCLUSIVE of the date given. `to = Sys.Date()` therefore
  # could never reach the session that had just closed: the cron fires at 21:30
  # UTC, Sys.Date() is still that day, so the window ended the day BEFORE and
  # the published data was permanently one trading day behind. The comment on
  # the cron said the 21:30 slot was chosen "so each run captures the same
  # day's close" -- it could not, and only runs that drifted past midnight UTC
  # (as #254 and #255 did, 5.5h and 4h late) ever picked up the latest session.
  # Verified against the vendor: from 2026-10-26 to 2026-10-30 returns
  # 10-26..10-29.
  #
  # So reach one day PAST today, then drop any session that has not finished.
  # That guard is not optional: Yahoo serves the in-progress day as a partial
  # bar from the opening bell, and a half-session treated as a daily bar is a
  # fabricated return that would flow straight into daily_alpha and the
  # ranking.
  now_utc      <- as.POSIXct(format(Sys.time(), tz = "UTC", usetz = FALSE), tz = "UTC")
  today_utc    <- as.Date(now_utc, tz = "UTC")
  last_session <- last_finished_session(now_utc)

  prices_raw <- tq_get(all_syms,
                       get  = "stock.prices",
                       from = today_utc - PRICE_LOOKBACK_DAYS,
                       to   = today_utc + 1)

  in_progress <- sum(prices_raw$date > last_session, na.rm = TRUE)
  if (in_progress > 0)
    message(glue("  Held back {in_progress} bar(s) from the unfinished session ",
                 "after {format(last_session)}."))
  prices_raw <- prices_raw %>% filter(date <= last_session)

  # ── Basis: returns are TOTAL returns, levels stay raw ──────────────────────
  #
  # Every RETURN below comes from Yahoo's `adjusted` column, which this same
  # tq_get call already returns. Until 2026-12-03 they came from `close`, which
  # subtracts each dividend from the series on its ex-date and never adds it
  # back, so the whole model measured price-only return and called it return.
  #
  # Measured over this exact window (1095 days, the real 195-name universe, on
  # 2026-12-02): total minus price-only is MO +44.3pp, VZ +26.6pp, T +22.2pp,
  # CVX +19.4pp, TROW +16.2pp, UPS +14.1pp, KO +14.1pp, PEP +8.8pp. It is not a
  # rounding error and it is not uniform, so it does not wash out of a
  # cross-sectional ranking -- it systematically penalised every dividend payer
  # against every non-payer.
  #
  # And SPY itself is +6.0pp over the same window, so the benchmark leg has to
  # move with the stock leg. A total-return stock measured against a price-only
  # index would overstate alpha by BOTH yields, which is a larger error than
  # the one being fixed.
  #
  # LEVELS are deliberately left on `close`: the moving averages, Bollinger
  # bands, RSI, MACD, ATR and the 52-week range are all statements about where
  # the price has actually traded, and a dividend-adjusted level is not a price
  # anyone saw. Nothing compares a level against a return, so the two bases
  # never meet.
  if (!"adjusted" %in% names(prices_raw))
    stop("tq_get returned no `adjusted` column. daily_ret and spy_ret are ",
         "total returns and have no fallback basis; coalescing onto `close` ",
         "would silently restore the price-only basis with every gate green. ",
         "Refusing to run.")

  # What the design actually needs from `adjusted` is that it is a valid
  # total-return series, which means the factor f = adjusted/close is
  # PIECEWISE CONSTANT: flat except for one step per ex-dividend date.
  #
  # Note what is NOT asserted. An earlier draft of this work required
  # adjusted == close on the newest bar, on the stated grounds that Yahoo
  # back-anchors the series there. That is not a vendor contract, it is luck of
  # timing: measured across the 195-name universe it held exactly for 192 of
  # 193 fetched symbols and failed persistently for NVDA, whose factor sits at
  # 0.998404 flat across the whole three years. Worse, 77 of 193 symbols have
  # had a single-bar adjustment above the 1e-4 threshold that draft used, so it
  # would have aborted all 195 names on a large share of nights. No bound on
  # that quantity separates either: the largest legitimate single ex-dividend
  # step in this universe is FIZZ at 10.63%, which is BIGGER than the whole
  # cumulative adjustment for a low yielder such as PEP (8.85%) -- and that
  # cumulative figure is what a genuine back-anchoring failure looks like.
  #
  # A constant factor cancels in adjusted/lag(adjusted), so NVDA's offset is
  # harmless to returns and only the SHAPE of the factor matters. Measured
  # separation for the test below, measured 2026-12-03: on real data the factor
  # moves on at most 14 of 750 bars (COST, 12 quarterly dividends plus two
  # specials) -- 1.9%, and no symbol exceeds that -- with off-step flatness
  # 5.1e-07; on a series corrupted by 1bp of drift per bar it moves on
  # essentially every bar and all 193 are flagged. Where the cut between those
  # two goes, and why it is not at the measured maximum, is argued below.
  basis <- prices_raw %>%
    filter(!is.na(close), !is.na(adjusted), close > 0) %>%
    group_by(symbol) %>% arrange(date, .by_group = TRUE) %>%
    mutate(.f = adjusted / close, .step = abs(.f / lag(.f) - 1)) %>%
    filter(is.finite(.step)) %>%
    summarize(bars = n(), moved = sum(.step > 1e-5), .groups = "drop") %>%
    # 15% of bars, not 5%. The measured maximum for a real payer in this
    # universe is 14 steps in 750 bars (COST: 12 quarterly plus two specials),
    # 1.9%, but a MONTHLY payer would step 36 times in 750 bars -- 4.8% -- and
    # a 5% cut would have sat one dividend away from flagging it. A series that
    # is not a total-return series moves on essentially every bar, so 15%
    # keeps roughly 3x headroom over a monthly schedule and still sits far
    # below the ~100% a drifting factor produces.
    mutate(drifting = bars >= 20 & moved > 0.15 * bars)

  bad_basis <- basis$symbol[basis$drifting]
  if (length(bad_basis) > 0.20 * max(nrow(basis), 1))
    stop("The adjustment factor drifts bar to bar on ", length(bad_basis),
         " of ", nrow(basis), " symbols (", paste(utils::head(bad_basis, 5),
         collapse = ", "), "). `adjusted` is not a total-return series on this ",
         "pull, so the returns below would not be returns of anything.")
  if (length(bad_basis) > 0) {
    # A handful of odd symbols are dropped, the same treatment incomplete bars
    # already get, rather than taking the whole universe down with them.
    message(glue("  Dropped {length(bad_basis)} symbol(s) whose adjustment ",
                 "factor drifts: {paste(utils::head(bad_basis, 5), collapse = ', ')}."))
    prices_raw <- prices_raw %>% filter(!symbol %in% bad_basis)
  }

  spy_ret <- prices_raw %>%
    filter(symbol == "SPY", !is.na(close), !is.na(adjusted)) %>%
    arrange(date) %>%
    # The adjusted RATIO, never the adjusted level: Yahoo rescales the whole
    # level series retroactively on each ex-date, so a level is only
    # comparable within one pull, while the ratio is the realised total return
    # of the session either way.
    transmute(date, spy_ret = (adjusted / lag(adjusted)) - 1)

  # Yahoo intermittently returns bars with NA OHLC in the middle of a series.
  # Every TTR indicator aborts on those ("Series contains non-leading NAs"),
  # which halted the entire pipeline on ~30% of runs.  Drop incomplete bars
  # per symbol before computing anything.
  prices <- prices_raw %>%
    filter(symbol != "SPY", !is.na(close), !is.na(high), !is.na(low),
           !is.na(adjusted))

  dropped <- nrow(prices_raw %>% filter(symbol != "SPY")) - nrow(prices)
  if (dropped > 0) message(glue("  Dropped {dropped} incomplete price bars before indicators."))

  # Absence must not read as all-clear. SPY trades every session, so the dates
  # in ITS own bars are the market calendar for this window -- no holiday table
  # to maintain and nothing to keep in sync. A session SPY has and the universe
  # does not is a real gap in the pull; a session SPY lacks too is a market
  # closure, which is not a problem and must not warn.
  spy_days <- sort(unique(prices_raw$date[prices_raw$symbol == "SPY"]))
  newest   <- suppressWarnings(max(prices$date, na.rm = TRUE))
  if (length(spy_days) > 0) {
    behind <- sessions_behind(newest, spy_days)
    message(glue("Newest session in the pull: {format(newest)} ",
                 "(benchmark reached {format(max(spy_days))})"))
    if (length(behind) > 0)
      warning(sprintf(
        "price pull is %d trading session(s) behind the benchmark: SPY has %s but no ticker does. The published data will end %s, and the freshness check in tools/verify_pipeline.R measures calendar days, so a single missed session does not trip it.",
        length(behind), paste(format(behind), collapse = ", "), format(newest)),
        call. = FALSE)
  }

  # ── 2. Technical indicators ────────────────────────────────────────────────
  message("Calculating technical indicators...")
  tech <- prices %>%
    group_by(symbol) %>%
    arrange(date) %>%
    mutate(
      ma20        = safe_calc(SMA(close, 20),  length(close)),
      ma50        = safe_calc(SMA(close, 50),  length(close)),
      ma200       = safe_calc(SMA(close, 200), length(close)),
      ema12       = safe_calc(EMA(close, 12),  length(close)),
      ema26       = safe_calc(EMA(close, 26),  length(close)),
      rsi14       = safe_calc(RSI(close, 14),  length(close)),
      macd_line   = safe_calc(MACD(close, 12, 26, 9)[, "macd"],   length(close)),
      macd_signal = safe_calc(MACD(close, 12, 26, 9)[, "signal"], length(close)),
      macd_hist   = macd_line - macd_signal,
      bb_upper    = safe_calc(TTR::BBands(cbind(close, close, close), n = 20)[, "up"],   length(close)),
      bb_lower    = safe_calc(TTR::BBands(cbind(close, close, close), n = 20)[, "dn"],   length(close)),
      bb_mid      = safe_calc(TTR::BBands(cbind(close, close, close), n = 20)[, "mavg"], length(close)),
      bb_pct      = (close - bb_lower) / (bb_upper - bb_lower),
      atr14       = safe_calc(ATR(cbind(high, low, close), 14)[, "atr"], length(close)),
      # Total return, from `adjusted`. The levels above stay on `close`.
      daily_ret   = (adjusted / lag(adjusted)) - 1,
      # The basis, carried into the published history so that which basis a
      # stored row is on is a fact in the file rather than something inferred
      # from the pipeline version that happened to write it. 1 means the name
      # paid nothing over the window; below 1 means it did.
      adj_factor  = adjusted / close,
      vol_ratio   = volume / lag(volume),
      vol20       = safe_calc(rollapply(daily_ret, 20, sd, na.rm = TRUE,
                              fill = NA, align = "right") * sqrt(252), length(close))
    ) %>%
    ungroup()

  # A reverse split arrives as a several-hundred-percent "return" that is not
  # performance: PRPL showed +2010% and BRCC +872%. Left alone these flow
  # straight into daily_alpha, the alpha score and therefore the live ranking —
  # BRCC sat at #2 on the site off a day that never happened. A split preserves
  # the value of a position, so the correct return is 0.
  ca <- corporate_action(tech$daily_ret, tech$vol_ratio)
  if (any(ca)) {
    hits <- tech[ca, ] %>% arrange(desc(abs(daily_ret)))
    message(glue("Neutralised {sum(ca)} corporate-action bars ",
                 "(price and volume moved opposite ways):"))
    for (i in seq_len(min(5, nrow(hits))))
      message(glue("    {hits$symbol[i]} {hits$date[i]}: ",
                   "{round(hits$daily_ret[i] * 100, 1)}% on ",
                   "{round(hits$vol_ratio[i], 2)}x volume"))
    tech$daily_ret[ca] <- 0
  }

  # ── 3. Alpha vs SPY ────────────────────────────────────────────────────────
  message("Computing daily alpha vs SPY...")
  tech <- tech %>%
    left_join(spy_ret, by = "date") %>%
    mutate(
      # Raw excess return (daily)
      daily_alpha = daily_ret - spy_ret,

      # Rolling beta: cov(stock, spy) / var(spy) over trailing 63 days
      # We compute it post-hoc in the summary below using lm per group
    )

  # compute_beta now lives in R/00_utils.R, sourced above, so the backtest
  # re-estimates beta with the SAME estimator this model scores on. It was a
  # local closure here and a different formula there; see the note on the
  # shared function for why one of them had to go.

  today <- max(tech$date, na.rm = TRUE)
  d1m   <- today - 30
  d3m   <- today - 90
  d6m   <- today - 180
  d1y   <- today - 365

  # ── 4. Per-ticker summary (today's snapshot) ──────────────────────────────
  message("Summarising per-ticker metrics...")
  summary_today <- tech %>%
    group_by(symbol) %>%
    arrange(date) %>%
    summarize(
      # ---- price levels ----
      price_now   = last(close),
      price_1m    = close[which.min(abs(date - d1m))],
      price_3m    = close[which.min(abs(date - d3m))],
      price_6m    = close[which.min(abs(date - d6m))],
      # Must be the bar nearest one year ago, not first(close).  first() was
      # equivalent only while the price pull was exactly one year long; with a
      # multi-year lookback it silently turns ret_1y into a multi-year return.
      price_1y    = close[which.min(abs(date - d1y))],

      # ---- returns ----
      ret_1m      = (price_now / price_1m) - 1,
      ret_3m      = (price_now / price_3m) - 1,
      ret_6m      = (price_now / price_6m) - 1,
      ret_1y      = (price_now / price_1y) - 1,

      # ---- technicals ----
      ma20        = last(ma20,        na_rm = TRUE),
      ma50        = last(ma50,        na_rm = TRUE),
      ma200       = last(ma200,       na_rm = TRUE),
      rsi14       = last(rsi14,       na_rm = TRUE),
      macd_line   = last(macd_line,   na_rm = TRUE),
      macd_signal = last(macd_signal, na_rm = TRUE),
      macd_hist   = last(macd_hist,   na_rm = TRUE),
      bb_upper    = last(bb_upper,    na_rm = TRUE),
      bb_lower    = last(bb_lower,    na_rm = TRUE),
      bb_pct      = last(bb_pct,      na_rm = TRUE),
      vol_annual  = last(vol20,       na_rm = TRUE),
      avg_vol_30  = mean(volume[date >= d1m], na.rm = TRUE),

      # ---- alpha (trailing 252 days of data available in this pull) ----
      beta             = compute_beta(daily_ret, spy_ret),
      # Jensen's alpha: mean excess return adjusted for beta * market return
      # annualised: multiply mean daily by 252
      spy_mean_daily   = mean(spy_ret[!is.na(spy_ret)], na.rm = TRUE),
      mean_daily_ret   = mean(daily_ret[!is.na(daily_ret)], na.rm = TRUE),
      mean_daily_alpha = mean(daily_alpha[!is.na(daily_alpha)], na.rm = TRUE),
      sd_daily_alpha   = sd(daily_alpha[!is.na(daily_alpha)], na.rm = TRUE),
      days_in_pull     = sum(!is.na(daily_alpha)),

      # Today's raw alpha (most recent observation)
      today_alpha      = last(daily_alpha, na_rm = TRUE),

      .groups = "drop"
    ) %>%
    mutate(
      # Jensen: E[R_i] - Rf - beta*(E[R_m] - Rf).  We set Rf≈0 for simplicity.
      jensen_alpha_ann = (mean_daily_ret - beta * spy_mean_daily) * 252,

      # Information ratio = annualised alpha / annualised tracking error
      tracking_error   = sd_daily_alpha * sqrt(252),
      info_ratio       = ifelse(tracking_error > 0,
                                (mean_daily_alpha * 252) / tracking_error,
                                NA_real_),

      # Technical composite scores (unchanged from before — used as filters)
      above_ma20   = price_now > ma20,
      above_ma50   = price_now > ma50,
      above_ma200  = price_now > ma200,
      golden_cross = ma50 > ma200,
      rsi_zone     = case_when(rsi14 >= 70 ~ "Overbought",
                               rsi14 <= 30 ~ "Oversold",
                               TRUE        ~ "Neutral"),
      macd_bullish = macd_line > macd_signal,
      trend_score  = case_when(
        above_ma50 & above_ma200 & golden_cross ~ 100,
        above_ma50 & above_ma200               ~ 80,
        above_ma50 & !above_ma200              ~ 55,
        !above_ma50 & above_ma200              ~ 35,
        TRUE                                   ~ 15),
      rsi_score    = case_when(
        is.na(rsi14)            ~ 50,
        rsi14 >= 50 & rsi14 < 65 ~ 85,
        rsi14 >= 65 & rsi14 < 70 ~ 65,
        rsi14 >= 70              ~ 30,
        rsi14 >= 40 & rsi14 < 50 ~ 45,
        TRUE                     ~ 20),
      ret3m_score  = percent_rank(replace_na(ret_3m, 0)) * 100,
      ret6m_score  = percent_rank(replace_na(ret_6m, 0)) * 100,
      macd_score   = ifelse(macd_bullish, 70, 30),
      momentum_score = (trend_score * 0.25 + rsi_score * 0.15 +
                          ret3m_score * 0.30 + ret6m_score * 0.20 +
                          macd_score * 0.10),
      across(where(is.numeric), ~ round(., 6))
    )

  # ── 5. Rebuild the compounding alpha history ───────────────────────────────
  # `tech` already carries daily_alpha for every symbol across the whole 1-year
  # price pull, but this step used to keep only the final day and append that
  # single row.  Two consequences: a newly added ticker needed ~63 live runs
  # before its alpha carried any weight, and every missed or failed run left a
  # permanent hole in the series.  Backfilling from `tech` uses realized past
  # excess returns — no look-ahead — so the history self-heals and new tickers
  # are weighted on the same evidence as long-tracked ones.
  # Schema is deliberately just date/symbol/daily_alpha.  The file previously
  # also carried mean_daily_alpha, jensen_alpha_ann, info_ratio, beta, ret_1m,
  # ret_3m and momentum_score, but nothing ever read them back — they are
  # recomputed from the price pull on every run.  Those seven columns were 70%
  # of a 4.7MB file that is rewritten and committed daily.  Dropping them is
  # what makes a multi-year window affordable.
  message("Rebuilding alpha history from the full price window...")
  if (!dir.exists(repo_file("data"))) dir.create(repo_file("data"), recursive = TRUE)

  window_history <- tech %>%
    filter(!is.na(daily_alpha)) %>%
    select(date, symbol, daily_alpha) %>%
    mutate(date = as.Date(date))

  history_path <- repo_file("data/alpha_history.csv")
  if (file.exists(history_path)) {
    existing <- tryCatch(
      read_csv(history_path, show_col_types = FALSE) %>%
        mutate(date = as.Date(date)) %>%
        select(any_of(c("date", "symbol", "daily_alpha"))),   # migrate old wide files
      error = function(e) NULL)
    if (!is.null(existing) && nrow(existing) > 0 &&
        all(c("date","symbol","daily_alpha") %in% names(existing))) {
      # Fresh data wins wherever this pull reaches; disk only backfills dates
      # the pull no longer covers.
      #
      # This previously kept every stored row except today's, and because the
      # distinct() below keeps the FIRST match, a bad bar could never be
      # corrected once written. Yahoo restates recent history routinely — it has
      # since withdrawn the BRCC bar entirely, yet the phantom +872% stayed in
      # alpha_history.csv and kept feeding the score.
      alpha_history <- merge_history(existing, window_history,
                                     keep_days = HISTORY_KEEP_DAYS)
    } else {
      alpha_history <- merge_history(NULL, window_history,
                                     keep_days = HISTORY_KEEP_DAYS)
    }
  } else {
    alpha_history <- merge_history(NULL, window_history,
                                   keep_days = HISTORY_KEEP_DAYS)
  }

  write_csv(alpha_history, history_path)
  message(glue("alpha_history.csv now has {nrow(alpha_history)} rows across ",
               "{n_distinct(alpha_history$date)} trading days."))

  # ── The SPY leg, stored once per DATE instead of once per row ──────────────
  #
  # The backtest has to re-estimate beta inside each formation window, which
  # needs daily_ret and spy_ret. alpha_history carries neither, and widening it
  # is the obvious fix and the wrong one twice over. First, its reader above
  # does select(any_of(c("date","symbol","daily_alpha"))), so an added column is
  # silently dropped on the next read. Second, the three-column schema is a
  # deliberate size decision -- the seven columns it used to carry were 70% of a
  # file that is rewritten and committed every single day.
  #
  # spy_ret takes ONE value per date. Stored beside every symbol it would be
  # 148,128 copies of 751 numbers; stored per date it is 751 rows. And the stock
  # leg does not need storing at all, because daily_alpha is DEFINED as
  # daily_ret - spy_ret a few hundred lines above, so
  #     daily_ret == daily_alpha + spy_ret
  # recovers it exactly. Verified on the 2026-12-03 book across 142,779 rows:
  # largest deviation 5.6e-17, zero rows off by more than 1e-12. An identity,
  # not an approximation.
  #
  # Merged and kept exactly like alpha_history so the two files stay the same
  # depth. If they ever drift the backtest refuses to run rather than scoring
  # the window it can cover -- see load_alpha_history in R/05_backtest.R.
  spy_history_path <- repo_file("data/spy_history.csv")
  spy_window <- spy_ret %>%
    filter(!is.na(spy_ret)) %>%
    mutate(date = as.Date(date)) %>%
    distinct(date, spy_ret)

  # One date must mean one benchmark return. If a pull ever yields two, the
  # join in the backtest would silently multiply rows and every beta after it
  # would be fitted on duplicated observations.
  if (anyDuplicated(spy_window$date))
    stop("spy_ret has more than one value on ", sum(duplicated(spy_window$date)),
         " date(s); the benchmark series must be one row per date.")

  spy_window <- spy_window %>% mutate(symbol = "SPY") %>%
    select(date, symbol, spy_ret)

  spy_existing <- if (file.exists(spy_history_path))
    tryCatch(read_csv(spy_history_path, show_col_types = FALSE) %>%
               mutate(date = as.Date(date)) %>%
               select(any_of(c("date", "symbol", "spy_ret"))),
             error = function(e) NULL) else NULL
  if (!is.null(spy_existing) &&
      !all(c("date", "symbol", "spy_ret") %in% names(spy_existing)))
    spy_existing <- NULL

  spy_hist_out <- merge_history(spy_existing, spy_window,
                               keep_days = HISTORY_KEEP_DAYS)
  write_csv(spy_hist_out, spy_history_path)
  message(glue("spy_history.csv now has {nrow(spy_hist_out)} dates ",
               "({min(spy_hist_out$date)} to {max(spy_hist_out$date)})."))

  # ── 6. Compute compounding rolling alpha metrics from full history ─────────
  message("Computing compounding alpha metrics from full history...")
  # Score on the return the market does NOT explain, not on raw excess.
  #
  # daily_alpha is daily_ret - spy_ret, so a high-beta name scores well simply
  # for carrying market risk while the market rises. The walk-forward equity
  # curve showed what that does: the book ran a beta of 1.49 and the BOTTOM
  # quintile still beat the index by 3.3 points a year, which is what a ranking
  # sorting on market exposure rather than skill looks like.
  #
  # Subtracting beta * spy_ret instead removes that. Measured over the same
  # window, it lowers the book's beta to 1.34, widens the top-to-bottom spread
  # from 14.5 to 18.3 points, cuts the worst drawdown from -33.4% to -28.7%,
  # and drops the bottom quintile to 18.0% against the index's 17.7% — the
  # control stops beating the market. Changed 2026-09-23.
  #
  # Beta is estimated over the same ALPHA_WINDOW the score uses, so it reflects
  # only data available on the scoring date. The residual is NOT stored: a beta
  # fitted today cannot be applied to a 2024 window without leaking the future,
  # so the backtest re-estimates it inside each formation window instead.
  rolling_alpha <- alpha_history %>%
    left_join(tech %>% select(symbol, date, daily_ret, spy_ret),
              by = c("symbol", "date")) %>%
    group_by(symbol) %>%
    arrange(date) %>%
    mutate(
      beta_window = compute_beta(utils::tail(daily_ret, ALPHA_WINDOW),
                                 utils::tail(spy_ret,  ALPHA_WINDOW)),
      # A single date the current pull did not supply falls back to raw
      # excess: alpha_history deliberately keeps a few dates that predate the
      # pull, and a handful among hundreds does not move the ranking.
      #
      # A symbol with no usable beta is different in kind. compute_beta needs
      # 20 paired observations, so once the price feed goes thin EVERY date
      # falls through and the whole scoring window silently becomes raw excess
      # vs SPY - the measure this project abandoned on 2026-09-23 because it
      # ranks market exposure as skill. QRVO shipped exactly that way: 5 fresh
      # bars behind 711 stored rows, alpha_score 67.7, 70th percentile, badged
      # Proven and Alpha Leader. Leave the residual NA instead and let
      # pct_scale place the symbol at neutral rather than rank it on the wrong
      # metric.
      daily_resid = ifelse(
        is.na(beta_window),
        NA_real_,
        ifelse(is.na(daily_ret) | is.na(spy_ret),
               daily_alpha,
               daily_ret - beta_window * spy_ret)),
      # Fresh evidence only: a date whose residual came from the stored
      # raw-excess fallback still feeds the alpha metrics, but it is not new
      # information and must not buy confidence. Measured on the live book
      # this separates cleanly - 192 of 194 symbols have 750 scored days and
      # keep full weight, while CRNX (0) and QRVO (5) lose it.
      resid_scored = !is.na(beta_window) & !is.na(daily_ret) & !is.na(spy_ret)
    ) %>%
    summarize(
      days_tracked      = n(),

      # Dates with live evidence behind them. days_tracked counts stored rows,
      # and merge_history preserves rows for symbols the pull never reached
      # (R/00_utils.R), so it measures how long a symbol has been on the books
      # rather than how much of its score rests on fresh data.
      days_scored       = sum(resid_scored),

      # Cumulative alpha over all available history (compounded)
      cum_alpha_all     = prod(1 + replace_na(daily_alpha, 0)) - 1,

      # Rolling windows (use available days if fewer than window)
      alpha_30d         = {
        d <- tail(daily_alpha[!is.na(daily_alpha)], 30)
        if (length(d) == 0) NA_real_ else prod(1 + d) - 1
      },
      alpha_63d         = {
        d <- tail(daily_resid[!is.na(daily_resid)], 63)
        if (length(d) == 0) NA_real_ else prod(1 + d) - 1
      },

      # These three carry 75% of the alpha score between them (30/25/20), and
      # averaging them over the whole history made the ranking immovable: one
      # new day shifts a 762-day mean by 0.13% of itself, so every stock moved
      # by the same negligible amount and the relative order never changed. The
      # top ten was byte-identical across four consecutive nightly runs and 172
      # of 195 scores did not change at all.
      #
      # A bounded window gives a new day 0.79% weight instead. The length is
      # not chosen because it backtested best — that would be fitting to this
      # sample. Long-horizon cross-sectional momentum is where the published
      # effect lives, and that prior is the whole justification for 126.
      #
      # What this comment used to add was: "and the walk-forward sweep
      # independently reproduced its signature: negative rank IC at short
      # formation windows (reversal), turning positive by 126 days." That
      # confirmation does not exist. Replayed over the 86 books shipped between
      # 2026-08-25 and 2026-11-30, the 5-day rank IC was negative in 21 of them
      # — positive three times out of four — ranged [-0.0279, +0.0732], and
      # changed sign between consecutive books 15 times. Every one of the nine
      # books where it reached |t| > 2 was POSITIVE, i.e. momentum, the opposite
      # of the claimed sign; the negative side has never got past t = -1.28.
      #
      # So the sweep does not corroborate the window, and the reversal leg is
      # not evidence for anything at this sample size — which is what the app's
      # own reversal section already says in as many words ("not four
      # independent confirmations — the windows overlap heavily and read the
      # same underlying returns"). Citing it here was the one place in the
      # project that treated it as support. The a-priori reason above stands on
      # its own and does not need it; a window justified by a statistic that
      # flips sign every other week would be fitted to noise, which is the
      # exact failure this comment set out to disclaim.
      alpha_hit_rate    = mean(utils::tail(daily_resid[!is.na(daily_resid)], ALPHA_WINDOW) > 0),

      # Annualised alpha & information ratio over the same window
      hist_mean_alpha   = mean(utils::tail(daily_resid[!is.na(daily_resid)], ALPHA_WINDOW)),
      hist_sd_alpha     = sd(utils::tail(daily_resid[!is.na(daily_resid)],   ALPHA_WINDOW)),
      hist_alpha_ann    = hist_mean_alpha * 252,
      hist_ir           = ifelse(hist_sd_alpha > 0,
                                 (hist_mean_alpha / hist_sd_alpha) * sqrt(252),
                                 NA_real_),

      # Confidence weight: ramps 0 → 1 as days_scored grows to 63 (one quarter)
      # After 63 scored days the signal is considered fully weighted.
      #
      # Keyed to days_scored, not days_tracked. Weighting on stored rows gave
      # QRVO a weight of 1.0 off 5 fresh bars because 711 old rows sat behind
      # them, which is the exact opposite of what this term exists to do.
      confidence_weight = pmin(days_scored / 63, 1.0),

      # Alpha streak: consecutive days with positive alpha (most recent)
      alpha_streak      = {
        signs <- rev(as.integer(daily_resid > 0))
        if (length(signs) == 0 || is.na(signs[1])) 0L
        else {
          streak <- 0L
          for (s in signs) {
            if (!is.na(s) && s == 1L) streak <- streak + 1L
            else break
          }
          streak
        }
      },

      .groups = "drop"
    )

  # ── 7. Merge and save ─────────────────────────────────────────────────────
  summary_out <- summary_today %>%
    left_join(rolling_alpha, by = "symbol")

  write_csv(summary_out, repo_file("data/momentum_scored.csv"))

  # Full price + indicator history for charting.
  #
  # Guarded, not a bare write_csv. tq_get above is unchecked: when Yahoo
  # throttles it returns a few recent sessions for every symbol instead of
  # three years, and that frame is non-empty, so nothing here used to stop it
  # replacing the file. safe_calc() turns the long indicators into NA at that
  # length, and the next run pulls the same short window and writes it again,
  # so the history is unrecoverable. See write_history_or_keep in R/00_utils.R.
  hist_out <- tech %>%
    select(symbol, date, open, high, low, close, volume,
           ma20, ma50, ma200, rsi14, macd_line, macd_signal,
           macd_hist, bb_upper, bb_lower, bb_mid,
           daily_ret, spy_ret, daily_alpha, adj_factor)
  wrote_hist <- write_history_or_keep(hist_out, repo_file("data/price_history.csv"))

  message(if (isTRUE(wrote_hist))
            "Saved: data/momentum_scored.csv + data/price_history.csv"
          else
            "Saved: data/momentum_scored.csv. KEPT the existing data/price_history.csv — see the warning above.")
  # Only names with a full window. Annualising a mean over 17 observations
  # gave CRNX 1179%/yr and this line reported it as the day's top alpha.
  top_alpha <- summary_out %>%
    filter(days_scored >= 63, is.finite(hist_alpha_ann)) %>%
    arrange(desc(hist_alpha_ann)) %>% slice(1)
  if (nrow(top_alpha) == 0)
    top_alpha <- summary_out %>% arrange(desc(hist_alpha_ann)) %>% slice(1)
  message(glue("Top alpha stock today: {top_alpha$symbol} ",
               "(ann. alpha {round(top_alpha$hist_alpha_ann*100,1)}%, ",
               "IR {round(top_alpha$hist_ir,2)}, ",
               "{top_alpha$days_scored} days scored)"))

  # Pass merged result upstream
  fund_data <- tryCatch(
    read_csv(repo_file("data/fundamentals_scored.csv"), show_col_types = FALSE),
    error = function(e) NULL
  )
  if (!is.null(fund_data)) {
    result <- merge(fund_data, summary_out, by = "symbol", all.x = TRUE)
  } else {
    result <- summary_out
  }
  result
}

if (!exists("SOURCED_BY_MASTER")) momentum_data <- run_module2()
