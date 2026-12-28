# =============================================================================
# MODULE 5 — WALK-FORWARD BACKTEST
#
# Question this answers: does the alpha score actually predict FORWARD excess
# return, or is it just describing the past?
#
# Method (out-of-sample by construction):
#   1. Step through rebalance dates every REBAL_DAYS trading days.
#   2. At each date t, score every symbol using ONLY daily_alpha up to t,
#      reproducing the live alpha_score_raw blend from 04_master_score.R.
#   3. Sort into quintiles, Q1 = highest score.
#   4. Measure realised alpha over the NEXT HOLD_DAYS days — data the score
#      could not have seen.
#   5. Aggregate across all rebalances.
#
# Headline metrics:
#   spread     — annualised Q1 alpha minus Q5 alpha.  If the score has no
#                predictive power this is ~0.
#   rank_ic    — Spearman correlation between score and forward alpha, averaged
#                over rebalances.  The cleanest single measure of skill.
#
# Nothing here is fit to the data: the weights come from the live model.
# =============================================================================
library(dplyr); library(readr); library(tidyr); library(glue)

# Must match ALPHA_WINDOW in 02_momentum.R, or this validates a configuration
# the live model does not use. It previously measured 63 days while the score
# averaged the whole history, so the two were never testing the same thing.
FORMATION_DAYS <- 126   # ~6 months, matching the live alpha window
# Three months forward. The classic momentum configuration is a 3-12 month
# formation held 3-12 months; 126/63 sits inside that. Measured at 21 days the
# same score gives IC +0.008, so the horizon is doing the work, not the factors.
HOLD_DAYS      <- 63
REBAL_DAYS     <- 21    # rebalance monthly
N_BUCKETS      <- 5     # quintiles: ~39 names each at a 195-stock universe
MIN_OBS        <- 40    # skip a symbol with too little formation history

# Newey-West Bartlett variance inflation. This lived inside run_equity_curve,
# which is the only reason the correction never reached the other three paths:
# the machinery existed, scoped where they could not see it, while run_backtest,
# run_component_diagnostic and run_reversal_test each divided by sqrt(n) as if
# their overlapping windows were independent draws. Same body, same default, so
# every number the equity curve publishes is unchanged by the move.
nw_vif <- function(x, q = HOLD_DAYS - 1L) {
  x <- x[is.finite(x)]; n <- length(x)
  if (n < q + 2) return(NA_real_)
  x <- x - mean(x); g0 <- sum(x^2) / n
  if (g0 == 0) return(NA_real_)
  s <- g0
  for (l in seq_len(q)) {
    s <- s + 2 * (1 - l / (q + 1)) * sum(x[-(1:l)] * x[1:(n - l)]) / n
  }
  s / g0
}

# The lag for a per-rebalance series, which is a structural fact rather than a
# fitted choice: a HOLD_DAYS forward window rebalanced every REBAL_DAYS shares
# days with the next ceiling(HOLD_DAYS/REBAL_DAYS) - 1 windows and with none
# after that. At 63/21 that is 2, and the shipped IC series agrees -- its
# autocorrelations run 0.40, 0.25, then -0.07, -0.02, i.e. the overlap is
# visible at exactly the two lags the geometry predicts. The equity path keeps
# its own default because it works on a daily series, not on rebalances.
OVERLAP_LAG <- max(1L, as.integer(ceiling(HOLD_DAYS / REBAL_DAYS)) - 1L)

# Overlap-corrected t for a per-rebalance series: the iid t divided by the
# square root of the variance inflation the overlap creates. Returns NA for the
# corrected figure when the series is too short to estimate the inflation, and
# reports which happened so a caller can publish both.
#
# The inflation is FLOORED AT 1, which makes this correction one-directional: it
# can shrink a statistic and never magnify one. The Bartlett estimate itself has
# no such bound -- negative sample autocovariance at the lag drives it under 1,
# and t/sqrt(v) then EXCEEDS the uncorrected t. That is not a rare corner.
# Measured here (20000 iid draws of 28 observations, the length of the shipped
# rank_ic series, at lag 2, seed 1): the unfloored estimate is below 1 in 63.3%
# of draws, median 0.9109, and among those draws the largest magnification of
# |t| is 2.069x. The same estimator already returns 0.6799 on this repo's own
# daily model-minus-SPY series, 0.9501 at lag 2.
#
# The floor is NOT a latent fix. An earlier version of this comment claimed the
# shipped rank_ic series "gives 1.6997, above the floor, so nothing in today's
# book moves" -- wrong on both counts. That series gives 1.6178 at the
# published lag of 2 (1.3783 / 1.7640 / 1.8444 at lags 1 / 3 / 4), so 1.6997 is
# this series at no lag at all; and the headline is only one of fifteen call
# sites. Two published figures did move on the 2026-12-02 book: the
# "Positive-alpha streak" component (measured 0.7335, t 1.011 -> published
# 1.180) and excess_t_nw (measured 0.6892, 2.002 -> 2.411, which crossed
# t_crit_95 = 2.3646 at 7 df). Figures in this comment are measurements from a
# dated book, not invariants; re-measure before relying on one.
#
# One-directional is what every consumer already assumes. The app calls the
# uncorrected figure "an upper bound on the true significance", and the
# `significant` flags below are set on the corrected one -- so an unfloored
# estimate could manufacture significance in the name of correcting for it.
# Floored, the corrected |t| is never the larger of the two: 0 of 20000 draws
# (lengths 4-40, seed 7) returned |t_nw| > |t| or vif < 1.
#
# The floored value is what goes into `vif`, because the page divides the raw t
# by sqrt(vif) in prose and that sentence has to be arithmetically true of the t
# published beside it.
#
# nw_vif() itself is deliberately NOT floored, and the two published families of
# VIF therefore mean different things. Keep them apart:
#   ic_nw_vif / nw_vif (component, reversal) = the DIVISOR actually applied.
#     The page quotes it inside "divides it by the square root of a %.2fx
#     variance inflation", so it has to be the number that was used.
#   nw_vif_vs_spy / nw_vif_vs_univ (equity) = the MEASURED Bartlett ratio,
#     published so a reader can see the estimate itself, floor and all. A value
#     below 1 is a real finding about that series -- negative autocorrelation at
#     the lag -- and rounding it up to 1 would hide it.
# What must never happen is dividing by the unfloored measurement and calling
# the result a correction, which is what the equity path did: see the floor at
# the two _t_nw assignments below.
#
# Two different quantities come out of this, and conflating them is how the
# first version of the floor destroyed the very number that motivated it. The
# MEASUREMENT (vif_measured) is what the series actually reports and may sit
# below 1; it is a finding and is published unaltered. The APPLIED DIVISOR
# (vif) is that measurement floored at 1, and it is what the division uses, so
# the published identity t_nw == t / sqrt(vif) holds exactly. Returning only
# the floored value wrote 1.0000 into nw_vif for a series that measured
# 0.7335, and no file or log kept the 0.7335.
overlap_t <- function(x, q = OVERLAP_LAG) {
  none <- list(t = NA_real_, t_nw = NA_real_, vif = NA_real_,
               vif_measured = NA_real_)
  x <- x[is.finite(x)]
  if (length(x) < 3) return(none)
  sdx <- stats::sd(x)
  if (!is.finite(sdx) || sdx == 0) return(none)
  t_iid <- mean(x) / (sdx / sqrt(length(x)))
  v_hat <- nw_vif(x, q)
  v <- if (is.na(v_hat)) NA_real_ else max(v_hat, 1)
  list(t   = t_iid,
       t_nw = if (is.na(v)) NA_real_ else t_iid / sqrt(v),
       vif  = v,
       vif_measured = v_hat)
}

# TRUE when the measurement was below 1 and the floor therefore bound, i.e. the
# published t_nw is the raw t and no deflation was applied. Used for console
# disclosure and published so the page can say so rather than printing a
# correction that did nothing.
floor_bound <- function(o)
  !is.na(o$vif_measured) && o$vif_measured < 1

# Reproduce the live alpha_score_raw blend (04_master_score.R) on a formation
# window.  Percentile ranks are computed cross-sectionally, as in production.
# ── One loader for the walk-forward history ─────────────────────────────────
#
# Three functions built this frame, with three identical copies of
#     select(date, symbol, daily_alpha)
# and that is precisely how the defect below survived. score_formation tests
# whether it was handed daily_ret and spy_ret and re-estimates beta if so, to
# mirror the live model, which since 2026-09-23 ranks on the beta-adjusted
# residual rather than on raw excess. All three callers dropped those two
# columns, so the test was never true: measured on the 2026-12-03 book, 0 of 3
# sampled formation windows entered the branch and all 193 symbols were scored
# on raw excess. Only run_equity_curve, which reads price_history.csv and keeps
# the columns, ever ran the intended metric.
#
# The site meanwhile told readers it ranks "by risk-adjusted excess return
# against SPY" and that "momentum in risk-adjusted excess return" does not
# predict forward performance. That conclusion was published about a quantity
# the walk-forward never measured.
#
# So there is now one loader and three callers. daily_ret is reconstructed
# rather than stored: daily_alpha is defined as daily_ret - spy_ret, so
# daily_ret == daily_alpha + spy_ret exactly (max deviation 5.6e-17 over
# 142,779 rows on the 2026-12-03 book).
# The scored quantity, in one place.
#
# The beta-adjusted residual, with the live model's two-case fallback: no
# usable beta means the symbol is not scored at all (NA), while a single row
# the price pull never reached falls back to raw excess for that row only.
# See the long note in score_formation for why those cases must stay distinct.
#
# This is a function rather than four copies of a nested ifelse because four
# copies of `select(date, symbol, daily_alpha)` are exactly how the defect this
# commit repairs stayed alive: the formation leg, the forward leg, the component
# leg and the reversal leg must agree on what they measure, and the cheapest way
# to guarantee that is for there to be one definition of it.
resid_or_excess <- function(daily_ret, spy_ret, beta, daily_alpha) {
  ifelse(is.na(beta), NA_real_,
         ifelse(is.na(daily_ret) | is.na(spy_ret), daily_alpha,
                daily_ret - beta * spy_ret))
}

# Beta for one rebalance, fitted on the sessions ENDING THE DAY BEFORE the
# forward window opens, so it uses only data available on the scoring date.
#
# run_backtest gets its betas out of score_formation, fitted on the formation
# window itself. The reversal leg cannot: it runs 5-, 10-, 21- and 63-day
# formations and compute_beta needs 20 paired observations, so a 5-day window
# would yield NA for every symbol and the leg would silently empty out. It uses
# this fixed trailing window instead. The window is clamped at the start of the
# series, never extended past ix - 1.
BETA_DAYS <- 126L

rebalance_betas <- function(hist, dates, ix, beta_days = BETA_DAYS) {
  lo <- max(1L, ix - beta_days)
  stopifnot(lo <= ix - 1L)
  hist %>%
    filter(date %in% dates[lo:(ix - 1L)]) %>%
    group_by(symbol) %>%
    summarize(beta = compute_beta(daily_ret, spy_ret), .groups = "drop")
}

load_alpha_history <- function(history_path,
                               spy_path = file.path(dirname(history_path),
                                                    "spy_history.csv"),
                               min_date_cover = 0.90) {
  ah <- read_csv(history_path, show_col_types = FALSE) %>%
    mutate(date = as.Date(date)) %>%
    filter(!is.na(daily_alpha)) %>%
    select(date, symbol, daily_alpha)

  if (!file.exists(spy_path))
    stop("no benchmark series at ", spy_path, ". The walk-forward re-estimates ",
         "beta inside each formation window and cannot do that without the SPY ",
         "leg. Run module 2 first, which writes it. Refusing to fall back to ",
         "raw excess: that is the metric this project abandoned on 2026-09-23 ",
         "and scoring it here while the site calls the result risk-adjusted is ",
         "the exact failure this loader exists to prevent.")

  spy <- read_csv(spy_path, show_col_types = FALSE) %>%
    mutate(date = as.Date(date)) %>%
    filter(!is.na(spy_ret)) %>%
    distinct(date, spy_ret)

  if (anyDuplicated(spy$date))
    stop(spy_path, " has more than one spy_ret on ",
         sum(duplicated(spy$date)), " date(s); the join below would duplicate ",
         "every row that matched and fit beta on repeated observations.")

  # Coverage is checked against the dates the walk-forward will actually use,
  # and it is FATAL rather than a warning. A thin benchmark series does not
  # produce a visibly wrong number: it produces NA betas, those symbols drop
  # out of per_sym, and the backtest reports a clean result computed over
  # whatever was left. Silence is the whole failure mode here.
  need  <- unique(ah$date)
  cover <- mean(need %in% spy$date)
  if (cover < min_date_cover)
    stop(sprintf(paste("the benchmark series covers only %.1f%% of the %d dates in %s",
                       "(need %.0f%%). beta cannot be estimated on the rest, so those",
                       "symbol-windows would silently leave the sample and the",
                       "walk-forward would report a result over an unstated subset."),
                 100 * cover, length(need), basename(history_path),
                 100 * min_date_cover))

  out <- ah %>%
    left_join(spy, by = "date") %>%
    mutate(daily_ret = daily_alpha + spy_ret)

  message(glue("Benchmark leg joined: {sum(!is.na(out$spy_ret))} of {nrow(out)} ",
               "rows carry spy_ret ({sprintf('%.1f', 100 * cover)}% of dates)."))
  out
}

score_formation <- function(fm, require_beta = TRUE) {
  # Mirror the live model, which scores on the part of a return the market does
  # not explain rather than on raw excess (02_momentum.R, changed 2026-09-23).
  # Beta is re-estimated inside THIS formation window, never carried in from
  # outside it: a beta fitted on later data would leak the future into the
  # ranking, which is the one error that would invalidate every number here.
  #
  # This used to be a silent capability test -- if the columns happened to be
  # present it adjusted, and otherwise it scored raw excess and said nothing.
  # Every caller that read alpha_history dropped those columns, so the branch
  # was dead and the entire walk-forward ran on the abandoned metric while the
  # site described the result as risk-adjusted. A test that cannot fail is not
  # a test, so it now stops instead.
  have <- all(c("daily_ret", "spy_ret") %in% names(fm))
  if (!have && require_beta)
    stop("score_formation needs daily_ret and spy_ret to re-estimate beta, and ",
         "was handed only: ", paste(names(fm), collapse = ", "), ". Scoring raw ",
         "excess instead would rank market exposure as skill -- the metric this ",
         "project abandoned on 2026-09-23. Use load_alpha_history(), which ",
         "supplies both. require_beta = FALSE is for demonstrating the old ",
         "behaviour in tests, not for production paths.")

  if (have) {
    fm <- fm %>%
      group_by(symbol) %>%
      mutate(
        # The shared estimator from R/00_utils.R, so this is the SAME formula
        # the live model scores on rather than a second implementation of the
        # same idea. The previous inline version divided a complete-observations
        # covariance by an all-observations variance, taking its two moments
        # over different row sets.
        .beta = compute_beta(daily_ret, spy_ret),
        # The live model's nested fallback, reproduced rather than approximated
        # (02_momentum.R, daily_resid). The two cases are different in kind and
        # collapsing them gets one of them wrong:
        #
        #   no usable BETA  -> NA. The symbol is not ranked at all. Falling back
        #     to raw excess here is what the live model refuses to do, because
        #     once a feed goes thin every date falls through and the whole
        #     window silently becomes the abandoned metric.
        #
        #   a single missing RETURN on an otherwise fine symbol -> raw excess
        #     for that row only. alpha_history deliberately keeps dates that
        #     predate the price pull, so those rows have no spy_ret to hedge
        #     with; 2.2% of its dates on the 2026-12-03 book. Dropping them
        #     would delete the oldest evidence from the earliest formation
        #     windows -- scoring them on 110 of 126 observations -- and the gap
        #     widens every night as the file accumulates past the 1095-day pull.
        daily_alpha = resid_or_excess(daily_ret, spy_ret, .beta, daily_alpha)
      ) %>%
      ungroup()
  } else {
    fm <- fm %>% mutate(.beta = NA_real_)
  }

  per_sym <- fm %>%
    group_by(symbol) %>%
    arrange(date) %>%
    summarize(
      # The formation beta, carried out so the forward leg can hedge with the
      # beta that was known on the scoring date rather than re-fitting one on
      # forward data, which would leak.
      beta       = dplyr::first(.beta),
      n_obs      = sum(!is.na(daily_alpha)),
      ann_alpha  = mean(daily_alpha, na.rm = TRUE) * 252,
      ir         = {
        s <- sd(daily_alpha, na.rm = TRUE)
        if (is.na(s) || s == 0) NA_real_
        else (mean(daily_alpha, na.rm = TRUE) / s) * sqrt(252)
      },
      hit_rate   = mean(daily_alpha > 0, na.rm = TRUE),
      alpha_63d  = {
        d <- tail(daily_alpha[!is.na(daily_alpha)], 63)
        if (length(d) == 0) NA_real_ else prod(1 + d) - 1
      },
      streak     = {
        s <- rev(daily_alpha[!is.na(daily_alpha)])
        k <- 0L
        for (v in s) { if (!is.na(v) && v > 0) k <- k + 1L else break }
        k
      },
      .groups = "drop"
    ) %>%
    filter(n_obs >= MIN_OBS)

  if (nrow(per_sym) < N_BUCKETS * 2) return(NULL)

  pr <- function(x) {
    if (all(is.na(x))) return(rep(0.5, length(x)))
    dplyr::percent_rank(x) * 100
  }

  per_sym %>%
    mutate(
      p_ann_alpha = pr(ann_alpha),
      p_ir        = pr(ir),
      p_hit_rate  = pr(hit_rate),
      p_alpha_63d = pr(alpha_63d),
      p_streak    = pr(streak),
      score = p_ann_alpha * 0.30 + p_ir * 0.25 + p_hit_rate * 0.20 +
              p_alpha_63d * 0.15 + p_streak * 0.10
    ) %>%
    filter(!is.na(score))
}

run_backtest <- function(history_path = "data/alpha_history.csv") {
  message("\n=== MODULE 5: WALK-FORWARD BACKTEST ===\n")

  if (!file.exists(history_path)) {
    message("No alpha history at ", history_path, " — skipping backtest.")
    return(NULL)
  }
  hist <- load_alpha_history(history_path)

  dates <- sort(unique(hist$date))
  message(glue("History: {nrow(hist)} rows, {n_distinct(hist$symbol)} symbols, ",
               "{length(dates)} trading days ({min(dates)} to {max(dates)})"))

  # Rebalance points need a full formation window behind and a hold window ahead.
  # The short-history check has to come BEFORE the seq(), not after it. With a
  # positive `by` and `to` below `from`, seq.default raises "wrong sign in 'by'
  # argument" rather than returning a zero-length vector, so `length(starts) ==
  # 0` was unreachable and the message below could never print: a short history
  # died on an opaque R error instead of the explanation it was written to give.
  # The same dead guard stood in all three walk-forward functions.
  if (length(dates) < FORMATION_DAYS + HOLD_DAYS + 1) {
    message("Not enough history for a walk-forward test — need at least ",
            FORMATION_DAYS + HOLD_DAYS + 1, " trading days, have ", length(dates), ".")
    return(NULL)
  }
  starts <- seq(FORMATION_DAYS + 1, length(dates) - HOLD_DAYS, by = REBAL_DAYS)
  message(glue("Formation {FORMATION_DAYS}d, hold {HOLD_DAYS}d, ",
               "{length(starts)} rebalances, {N_BUCKETS} buckets\n"))

  per_rebal <- list()
  ic_rows   <- list()

  for (i in seq_along(starts)) {
    ix     <- starts[i]
    t_date <- dates[ix]
    fm_dates <- dates[(ix - FORMATION_DAYS):(ix - 1)]
    fw_dates <- dates[ix:min(ix + HOLD_DAYS - 1, length(dates))]

    scored <- score_formation(hist %>% filter(date %in% fm_dates))
    if (is.null(scored)) next

    # The forward leg, on BOTH bases and named for which is which.
    #
    # The formation side ranks on the beta-adjusted residual, so measuring the
    # outcome in raw excess asked whether a residual-based score predicts a
    # quantity it was not built to predict -- and a high-beta name carries
    # positive raw excess in a rising market whatever its skill, which is the
    # exact confound the residual exists to remove.
    #
    # The hedge uses the FORMATION beta, carried out of score_formation. Beta
    # was known on the scoring date, so applying it forward leaks nothing;
    # re-fitting it on the forward window would. The two sides do then share
    # one estimate per symbol, and that shared estimation error contributes
    # S*M*Var(beta_hat) to the cross-sectional covariance, where S and M are
    # the formation and forward market returns -- an artifact, not skill.
    # Measured under a zero-alpha null on the real SPY path (190 symbols,
    # 348 rebalances, betas 0.6-1.8): mean IC -0.0045 +/- 0.0041, t = -1.10,
    # against +0.0033 +/- 0.0041 for an independently-estimated beta. Both sit
    # at zero, so the artifact is bounded near |IC| < 0.01, an order of
    # magnitude under a working signal. test-forward-basis.R keeps that null in
    # the suite so the bound is re-checked rather than remembered.
    forward <- hist %>%
      filter(date %in% fw_dates) %>%
      left_join(scored %>% select(symbol, beta), by = "symbol") %>%
      group_by(symbol) %>%
      summarize(
        fwd_mean_resid  = mean(resid_or_excess(daily_ret, spy_ret, beta,
                                               daily_alpha), na.rm = TRUE),
        fwd_cum_resid   = prod(1 + resid_or_excess(daily_ret, spy_ret, beta,
                                                   daily_alpha)) - 1,
        # Raw excess vs SPY, retained and published because it is what an
        # unhedged holder of the bucket actually earned. It is reported; it is
        # NOT what the IC or the bucket ordering is computed on.
        fwd_mean_excess = mean(daily_alpha, na.rm = TRUE),
        fwd_cum_excess  = prod(1 + daily_alpha) - 1,
        fwd_days        = n(),
        .groups = "drop"
      )

    joined <- inner_join(scored %>% select(symbol, score), forward, by = "symbol") %>%
      filter(!is.na(fwd_mean_resid))
    if (nrow(joined) < N_BUCKETS * 2) next

    # Rank information coefficient for this rebalance, on the residual.
    ic <- suppressWarnings(cor(joined$score, joined$fwd_mean_resid,
                               method = "spearman", use = "complete.obs"))
    ic_rows[[length(ic_rows) + 1]] <- tibble(rebalance_date = t_date, rank_ic = ic,
                                             n_stocks = nrow(joined))

    joined <- joined %>%
      mutate(bucket = ntile(desc(score), N_BUCKETS))   # bucket 1 = highest score

    per_rebal[[length(per_rebal) + 1]] <- joined %>%
      group_by(bucket) %>%
      summarize(
        rebalance_date = t_date,
        mean_daily_alpha = mean(fwd_mean_resid, na.rm = TRUE),
        cum_alpha        = mean(fwd_cum_resid,  na.rm = TRUE),
        hit_rate         = mean(fwd_mean_resid > 0, na.rm = TRUE),
        # The unhedged figure alongside, so the page can say what the bucket
        # earned as well as what the hedged version of it earned.
        mean_daily_excess = mean(fwd_mean_excess, na.rm = TRUE),
        cum_excess        = mean(fwd_cum_excess,  na.rm = TRUE),
        n_stocks         = n(),
        .groups = "drop"
      )
  }

  if (length(per_rebal) == 0) {
    message("No usable rebalances — skipping backtest.")
    return(NULL)
  }

  detail <- bind_rows(per_rebal)
  ics    <- bind_rows(ic_rows)

  summary_tbl <- detail %>%
    group_by(bucket) %>%
    summarize(
      periods          = n(),
      ann_alpha        = mean(mean_daily_alpha, na.rm = TRUE) * 252,
      alpha_ir         = {
        s <- sd(mean_daily_alpha, na.rm = TRUE)
        if (is.na(s) || s == 0) NA_real_
        else (mean(mean_daily_alpha, na.rm = TRUE) / s) * sqrt(252 / HOLD_DAYS)
      },
      hit_rate         = mean(hit_rate, na.rm = TRUE),
      # The unhedged counterpart of ann_alpha, published so the page can state
      # what the bucket earned against SPY as well as what it earned after its
      # market exposure was removed. Before 2026-12-04 ann_alpha WAS this
      # number while being labelled risk-adjusted.
      ann_excess       = mean(mean_daily_excess, na.rm = TRUE) * 252,
      avg_cum_alpha    = mean(cum_alpha, na.rm = TRUE),
      worst_period     = min(cum_alpha, na.rm = TRUE),
      avg_n            = round(mean(n_stocks)),
      .groups = "drop"
    ) %>%
    mutate(bucket_label = paste0("Q", bucket,
                                 ifelse(bucket == 1, " (highest score)",
                                 ifelse(bucket == N_BUCKETS, " (lowest score)", "")))) %>%
    arrange(bucket)

  top    <- summary_tbl$ann_alpha[summary_tbl$bucket == 1]
  bottom <- summary_tbl$ann_alpha[summary_tbl$bucket == N_BUCKETS]
  spread <- top - bottom
  mean_ic <- mean(ics$rank_ic, na.rm = TRUE)
  # t-stat of the IC series: is the mean IC distinguishable from zero?
  ic_t <- if (nrow(ics) > 1 && sd(ics$rank_ic, na.rm = TRUE) > 0)
    mean_ic / (sd(ics$rank_ic, na.rm = TRUE) / sqrt(nrow(ics))) else NA_real_
  # The same figure with the overlap taken out. Dividing by sqrt(n) treats the
  # rebalances as independent draws, and at hold 63 / rebalance 21 each forward
  # window shares two thirds of its days with the next, so n = 28 is closer to
  # 9 or 10 effective observations. The app branches on this statistic at a hard
  # |t| > 2, which is why the correction has to be published and not just
  # mentioned: on the 2026-11-17 book the uncorrected t was 2.59 and the
  # corrected 1.78, i.e. the page asserted the result "clears the conventional
  # |t| > 2 bar" on a number that does not clear it.
  ic_ov <- overlap_t(ics$rank_ic)

  headline <- tibble(
    formation_days = FORMATION_DAYS,
    hold_days      = HOLD_DAYS,
    rebalances     = nrow(ics),
    n_buckets      = N_BUCKETS,
    q1_ann_alpha   = top,
    q5_ann_alpha   = bottom,
    spread_ann     = spread,
    # The same two buckets on the UNHEDGED basis, published so the page can
    # state both. Until 2026-12-04 q1_ann_alpha WAS this number: the formation
    # side was scored on raw excess, the forward side measured raw excess, and
    # the page called the result risk-adjusted. Keeping both visible is what
    # makes the basis checkable by a reader rather than a claim they have to
    # take on trust.
    q1_ann_excess  = summary_tbl$ann_excess[summary_tbl$bucket == 1],
    q5_ann_excess  = summary_tbl$ann_excess[summary_tbl$bucket == N_BUCKETS],
    # Named explicitly rather than implied by a column name, so a future reader
    # (or a verifier) can assert which quantity these figures are on.
    forward_basis  = "beta_adjusted_residual",
    mean_rank_ic   = mean_ic,
    ic_t_stat      = ic_t,
    # Published alongside, never instead of: a reader can see how large the
    # correction is, which is the same reason the equity path publishes
    # nw_vif_vs_univ next to edge_vs_univ_t.
    ic_t_stat_nw   = ic_ov$t_nw,
    ic_nw_vif      = ic_ov$vif,
    # The measurement, unfloored. Equal to ic_nw_vif except when the floor
    # bound, and then it is the only record of what the series reported.
    ic_nw_vif_measured = ic_ov$vif_measured,
    ic_overlap_lag = OVERLAP_LAG,
    monotonic      = all(diff(summary_tbl$ann_alpha) <= 0),
    # Stamped by the run that produced these numbers, so the page can say when
    # they were measured. Every backtest call in the nightly is wrapped in a
    # tryCatch that only message()s, and the copy step ships whatever is in
    # data/ regardless -- so a failed backtest silently republishes yesterday's
    # figures. Nothing else in the pipeline records that this ran.
    generated_at   = backtest_stamp()
  )

  if (!dir.exists("data")) dir.create("data", recursive = TRUE)
  write_csv(summary_tbl, "data/backtest_summary.csv")
  write_csv(detail,      "data/backtest_detail.csv")
  write_csv(ics,         "data/backtest_ic.csv")
  write_csv(headline,    "data/backtest_headline.csv")

  message("\n--- RESULTS (out-of-sample) ---")
  for (i in seq_len(nrow(summary_tbl))) {
    r <- summary_tbl[i, ]
    message(glue("  {r$bucket_label}: ann alpha {sprintf('%+.2f%%', r$ann_alpha*100)}  ",
                 "IR {sprintf('%.2f', r$alpha_ir)}  hit {sprintf('%.0f%%', r$hit_rate*100)}  ",
                 "n={r$avg_n}"))
  }
  message(glue("\n  Q1 - Q5 spread: {sprintf('%+.2f%%', spread*100)} annualised"))
  message(glue("  Mean rank IC:   {sprintf('%+.4f', mean_ic)} (t = {sprintf('%.2f', ic_t)})"))
  message(glue("  Monotonic across buckets: {headline$monotonic}"))
  if (is.na(ic_t) || abs(ic_t) < 2) {
    message("  -> IC is not statistically distinguishable from zero at this sample size.")
  } else if (mean_ic > 0) {
    message("  -> Score shows positive predictive power.")
  } else {
    message("  -> Score is inversely related to forward alpha.")
  }

  list(summary = summary_tbl, detail = detail, ic = ics, headline = headline)
}

# =============================================================================
# COMPONENT DIAGNOSTIC
#
# run_backtest() measures the 5-way blend and finds an IC near zero.  That
# leaves one question open: is the whole premise dead, or does one component
# carry information the other four dilute away?
#
# This runs the identical walk-forward loop but correlates each RAW component
# with forward alpha separately, instead of the blend.  Reuses
# score_formation() so the components can never drift from the live model.
#
# Reading it: mean_ic is the average Spearman correlation between the component
# and forward excess return.  t_stat tests whether that mean differs from zero
# across rebalances — |t| > 2 is the conventional bar.  pct_positive is how
# often the correlation had the expected sign, where 50% is a coin flip.
# =============================================================================
COMPONENTS <- c(
  ann_alpha = "Annualised alpha",
  ir        = "Information ratio",
  hit_rate  = "Hit rate vs SPY",
  alpha_63d = "Alpha, trailing 63d",
  streak    = "Positive-alpha streak",
  score     = "Blended score (baseline)"
)

run_component_diagnostic <- function(history_path = "data/alpha_history.csv") {
  message("\n=== COMPONENT DIAGNOSTIC ===\n")

  if (!file.exists(history_path)) {
    message("No alpha history — skipping component diagnostic.")
    return(NULL)
  }
  hist <- load_alpha_history(history_path)

  dates  <- sort(unique(hist$date))
  # Before the seq(), for the reason given in run_backtest.
  if (length(dates) < FORMATION_DAYS + HOLD_DAYS + 1) {
    message("Not enough history for the component diagnostic — need ",
            FORMATION_DAYS + HOLD_DAYS + 1, " trading days, have ", length(dates), ".")
    return(NULL)
  }
  starts <- seq(FORMATION_DAYS + 1, length(dates) - HOLD_DAYS, by = REBAL_DAYS)

  rows <- list()
  for (ix in starts) {
    fm_dates <- dates[(ix - FORMATION_DAYS):(ix - 1)]
    fw_dates <- dates[ix:min(ix + HOLD_DAYS - 1, length(dates))]

    scored <- score_formation(hist %>% filter(date %in% fm_dates))
    if (is.null(scored)) next

    # Forward on the residual, hedged with the formation beta that
    # score_formation already fitted -- the same quantity the components are
    # being correlated against in run_backtest, so the two legs agree.
    forward <- hist %>%
      filter(date %in% fw_dates) %>%
      left_join(scored %>% select(symbol, beta), by = "symbol") %>%
      group_by(symbol) %>%
      summarize(fwd = mean(resid_or_excess(daily_ret, spy_ret, beta,
                                           daily_alpha), na.rm = TRUE),
                .groups = "drop")

    j <- inner_join(scored, forward, by = "symbol") %>% filter(!is.na(fwd))
    if (nrow(j) < 20) next

    for (cmp in names(COMPONENTS)) {
      if (!cmp %in% names(j)) next
      v <- j[[cmp]]
      if (sum(!is.na(v)) < 20 || length(unique(v[!is.na(v)])) < 3) next
      ic <- suppressWarnings(cor(v, j$fwd, method = "spearman", use = "complete.obs"))
      if (!is.na(ic)) rows[[length(rows) + 1]] <-
        tibble(rebalance_date = dates[ix], component = cmp, ic = ic)
    }
  }

  if (length(rows) == 0) {
    message("No usable rebalances for the component diagnostic.")
    return(NULL)
  }

  per_rebal <- bind_rows(rows)
  out <- per_rebal %>%
    group_by(component) %>%
    summarize(
      rebalances   = n(),
      mean_ic      = mean(ic, na.rm = TRUE),
      ic_sd        = sd(ic, na.rm = TRUE),
      t_stat       = {
        s <- sd(ic, na.rm = TRUE)
        if (is.na(s) || s == 0) NA_real_ else mean(ic, na.rm = TRUE) / (s / sqrt(n()))
      },
      # Overlap-corrected, for the reason given on the IC path in run_backtest.
      # These windows overlap identically, so every component t carried the same
      # inflation: on the 2026-11-17 book ann_alpha 2.47 -> 1.67, score 2.59 ->
      # 1.78, ir 2.34 -> 1.60, which moved all three from flagged to not.
      t_stat_nw    = overlap_t(ic)$t_nw,
      nw_vif       = overlap_t(ic)$vif,
      nw_vif_measured = overlap_t(ic)$vif_measured,
      pct_positive = mean(ic > 0, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      label       = unname(COMPONENTS[component]),
      # The flag is set from the corrected statistic, and ONLY from it. It
      # drives an unqualified claim on the page ("At least one component clears
      # the significance bar on its own"), so flagging on the inflated figure
      # meant the strongest sentence the app can print rested on the weakest
      # version of the test.
      #
      # No fallback to t_stat. The correction now only ever shrinks a statistic
      # (see overlap_t), so coalescing to the uncorrected t set the flag on the
      # LARGER of the two whenever the inflation was unestimable -- the one
      # direction that manufactures significance. It is also undetectable
      # downstream: the app prints t_stat_nw next to the flag whenever ANY row
      # carries a correction and states "the flag is set on the overlap-
      # corrected t-statistic", so a row that fell back was described by prose
      # written about the other rows. Measured here, the fallback is reachable at
      # exactly one series length: nw_vif needs OVERLAP_LAG + 2 = 4 observations,
      # so at 3 rebalances t_stat is finite and t_stat_nw is NA, at 2 both are
      # NA, and from 4 up both are finite. Refusing the flag there publishes
      # "not established" rather than a verdict taken on a number the page does
      # not show, and the raw t_stat stays in the file for a reader to see.
      significant = !is.na(t_stat_nw) & abs(t_stat_nw) > 2
    ) %>%
    arrange(desc(abs(mean_ic)))

  if (!dir.exists("data")) dir.create("data", recursive = TRUE)
  write_csv(out, "data/backtest_components.csv")

  # t_nw is the flagged figure, so it is printed first and labelled; the raw t
  # follows in brackets. Printing the raw one alone put a number beside a flag
  # taken on a different number, with nothing saying so -- the same misreading
  # the app table was fixed for, and the gap is not cosmetic: on the
  # 28-rebalance rank_ic series shipped 2026-12-02 the pair is t 1.4416
  # against t_nw 1.1334 at a vif of 1.6178 (an earlier version of this comment
  # carried 0.9432 / 0.7235 / 1.6997 from a book that had already rolled).
  # NA prints as "    NA" at %6.2f, the same width as a value,
  # so the columns stay aligned when the correction is unestimable.
  message(glue("Component ICs over {max(out$rebalances)} rebalances ",
               "(formation {FORMATION_DAYS}d, hold {HOLD_DAYS}d). ",
               "t_nw is overlap-corrected and is the figure the flag is taken ",
               "on; raw t in brackets:\n"))
  for (i in seq_len(nrow(out))) {
    r <- out[i, ]
    message(glue("  {sprintf('%-26s', r$label)} IC {sprintf('%+.4f', r$mean_ic)}  ",
                 "t_nw {sprintf('%6.2f', r$t_stat_nw)} ",
                 "(raw {sprintf('%6.2f', r$t_stat)})  ",
                 "pos {sprintf('%3.0f%%', r$pct_positive*100)}  ",
                 "{ifelse(r$significant, '<-- SIGNIFICANT', '')}"))
  }
  n_est <- sum(!is.na(out$t_stat_nw))
  if (any(out$significant)) {
    hits <- out %>% filter(significant)
    message(glue("\n  {nrow(hits)} component(s) clear |t_nw| > 2 — the blend may ",
                 "be diluting real signal."))
  } else if (n_est == 0) {
    # Absence of a flag is not absence of signal when no flag could be set:
    # the correction needs OVERLAP_LAG + 2 rebalances to estimate at all.
    message("\n  No component has an estimable overlap correction at this ",
            "rebalance count, so no flag is set in either direction. The ",
            "uncorrected t is in the file; nothing here settles the question.")
  } else {
    message(glue("\n  No component clears |t_nw| > 2 ({n_est} of {nrow(out)} ",
                 "with an estimable correction). The signal is absent at the ",
                 "component level too, not merely diluted by the blend."))
  }

  out
}

# =============================================================================
# REVERSAL TEST
#
# The component diagnostic turned up something the model did not predict: of
# the six measures, `streak` had the largest magnitude, it was NEGATIVE
# (IC -0.024, correct sign only 44% of the time), and it points against the
# momentum premise the whole score is built on.  Short-term reversal is a
# documented effect, so the honest next step is to test it rather than ignore
# a result that disagrees with the design.
#
# Method: the same walk-forward harness, but correlating TRAILING alpha with
# FORWARD alpha directly.  The sign of that correlation is the whole answer —
#   negative => losers outperform      (reversal)
#   positive => winners outperform     (momentum)
# Several formation windows are tested because reversal and momentum operate
# at different horizons; short windows are where reversal usually shows up.
#
# Rebalance dates are held constant across windows so the formation length is
# the only thing that varies.
#
# Multiple testing is accounted for: testing 4 windows means 4 chances at a
# false positive, so significance is judged against a Bonferroni-adjusted
# |t| > 2.5 rather than the usual 2.0.
# =============================================================================
REVERSAL_FORMATIONS <- c(5, 10, 21, 63)   # trading days
REVERSAL_T_BAR      <- 2.5                # Bonferroni-adjusted for 4 windows

run_reversal_test <- function(history_path = "data/alpha_history.csv") {
  message("\n=== REVERSAL TEST ===\n")

  if (!file.exists(history_path)) {
    message("No alpha history — skipping reversal test.")
    return(NULL)
  }
  hist <- load_alpha_history(history_path)

  dates  <- sort(unique(hist$date))
  longest <- max(REVERSAL_FORMATIONS)
  # Before the seq(), for the reason given in run_backtest. This leg starts at
  # `longest + 1` rather than FORMATION_DAYS + 1, so its requirement is its own.
  if (length(dates) < longest + HOLD_DAYS + 1) {
    message("Not enough history for the reversal test — need ",
            longest + HOLD_DAYS + 1, " trading days, have ", length(dates), ".")
    return(NULL)
  }
  starts <- seq(longest + 1, length(dates) - HOLD_DAYS, by = REBAL_DAYS)

  rows <- list()
  for (fdays in REVERSAL_FORMATIONS) {
    for (ix in starts) {
      fm_dates <- dates[(ix - fdays):(ix - 1)]
      fw_dates <- dates[ix:min(ix + HOLD_DAYS - 1, length(dates))]

      # Both legs on the residual, hedged with one beta per symbol fitted on
      # the 126 sessions ending at ix - 1. A 5-day formation cannot produce a
      # beta of its own, and correlating raw trailing excess with raw forward
      # excess is a test of the metric this project abandoned -- while the page
      # reports the outcome as "reversal in risk-adjusted excess return".
      bt_ <- rebalance_betas(hist, dates, ix)

      trailing <- hist %>%
        filter(date %in% fm_dates) %>%
        left_join(bt_, by = "symbol") %>%
        group_by(symbol) %>%
        summarize(n_obs = sum(!is.na(resid_or_excess(daily_ret, spy_ret, beta,
                                                     daily_alpha))),
                  trail = prod(1 + resid_or_excess(daily_ret, spy_ret, beta,
                                                   daily_alpha)) - 1,
                  .groups = "drop") %>%
        filter(n_obs >= max(3, floor(fdays * 0.6)))

      forward <- hist %>%
        filter(date %in% fw_dates) %>%
        left_join(bt_, by = "symbol") %>%
        group_by(symbol) %>%
        summarize(fwd = mean(resid_or_excess(daily_ret, spy_ret, beta,
                                             daily_alpha), na.rm = TRUE),
                  .groups = "drop")

      j <- inner_join(trailing, forward, by = "symbol") %>%
        filter(!is.na(trail), !is.na(fwd))
      if (nrow(j) < N_BUCKETS * 4) next

      ic <- suppressWarnings(cor(j$trail, j$fwd, method = "spearman",
                                 use = "complete.obs"))
      # Long the worst trailing performers, short the best.  Positive spread
      # means the losers went on to beat the winners — reversal paying off.
      j <- j %>% mutate(bucket = ntile(trail, N_BUCKETS))   # 1 = worst trailing
      losers  <- mean(j$fwd[j$bucket == 1],         na.rm = TRUE)
      winners <- mean(j$fwd[j$bucket == N_BUCKETS], na.rm = TRUE)

      if (!is.na(ic)) rows[[length(rows) + 1]] <- tibble(
        formation_days = fdays, rebalance_date = dates[ix],
        ic = ic, ls_spread = losers - winners)
    }
  }

  if (length(rows) == 0) {
    message("No usable rebalances for the reversal test.")
    return(NULL)
  }

  per_rebal <- bind_rows(rows)
  tstat <- function(x) {
    s <- sd(x, na.rm = TRUE)
    if (is.na(s) || s == 0) NA_real_ else mean(x, na.rm = TRUE) / (s / sqrt(sum(!is.na(x))))
  }

  out <- per_rebal %>%
    group_by(formation_days) %>%
    summarize(
      rebalances     = n(),
      mean_ic        = mean(ic, na.rm = TRUE),
      ic_t           = tstat(ic),
      # Overlap-corrected companions. Each reversal row's forward window is
      # HOLD_DAYS regardless of its formation length, so they all overlap to the
      # same depth and all four rows carried the same inflation.
      ic_t_nw        = overlap_t(ic)$t_nw,
      ic_nw_vif      = overlap_t(ic)$vif,
      ic_nw_vif_measured = overlap_t(ic)$vif_measured,
      pct_negative   = mean(ic < 0, na.rm = TRUE),     # how often reversal held
      ls_spread_ann  = mean(ls_spread, na.rm = TRUE) * 252,
      ls_t           = tstat(ls_spread),
      ls_t_nw        = overlap_t(ls_spread)$t_nw,
      .groups = "drop"
    ) %>%
    mutate(
      # REVERSAL_T_BAR is already Bonferroni-adjusted for the four windows, but
      # multiplicity and overlap are different problems: the bar handles testing
      # four hypotheses, not the fact that each window's own observations share
      # two thirds of their forward days. Both corrections apply, so the bar is
      # kept and the statistic it is compared against is the corrected one.
      #
      # ic_t_nw directly, with no coalesce to ic_t -- the same choice and the
      # same reason as the component flag above. The correction only ever shrinks
      # a statistic now (see overlap_t), so falling back to the uncorrected t
      # compared the LARGER of the two against the bar exactly when the
      # inflation could not be estimated, which is the one direction that
      # manufactures a verdict. Unestimable reads as "undetermined", which this
      # case_when already had a branch for and which the page prints as the
      # verdict; ic_t stays in the file beside it.
      effect      = dplyr::case_when(
        is.na(ic_t_nw)                  ~ "undetermined",
        abs(ic_t_nw) <= REVERSAL_T_BAR  ~ "none",
        mean_ic < 0                     ~ "reversal",
        TRUE                            ~ "momentum"),
      significant = !is.na(ic_t_nw) & abs(ic_t_nw) > REVERSAL_T_BAR
    ) %>%
    arrange(formation_days)

  if (!dir.exists("data")) dir.create("data", recursive = TRUE)
  write_csv(out, "data/reversal_results.csv")

  # t_nw first and labelled, raw t in brackets, for the reason given on the
  # component loop above: the verdict column on this line is taken on t_nw, so
  # printing only ic_t put the flag beside a different number. NA prints as
  # "   NA" at %5.2f, the same width as a value, so the columns stay aligned.
  message(glue("Trailing vs forward alpha, {max(out$rebalances)} rebalances, ",
               "hold {HOLD_DAYS}d. Negative IC = reversal. t_nw is ",
               "overlap-corrected and is the figure the verdict is taken on; ",
               "raw t in brackets.\n"))
  for (i in seq_len(nrow(out))) {
    r <- out[i, ]
    message(glue("  formation {sprintf('%2d', r$formation_days)}d: ",
                 "IC {sprintf('%+.4f', r$mean_ic)} ",
                 "(t_nw {sprintf('%5.2f', r$ic_t_nw)}, raw {sprintf('%5.2f', r$ic_t)})  ",
                 "L/S {sprintf('%+6.2f%%', r$ls_spread_ann*100)} ",
                 "(t_nw {sprintf('%5.2f', r$ls_t_nw)}, raw {sprintf('%5.2f', r$ls_t)})  ",
                 "{r$effect}{ifelse(r$significant, '  <-- SIGNIFICANT', '')}"))
  }
  message(glue("\n  Significance bar |t_nw| > {REVERSAL_T_BAR} ",
               "(Bonferroni-adjusted for {length(REVERSAL_FORMATIONS)} windows)."))
  n_est <- sum(!is.na(out$ic_t_nw))
  if (any(out$significant)) {
    hit <- out %>% filter(significant) %>% slice(1)
    message(glue("  -> {hit$effect} detected at the {hit$formation_days}-day ",
                 "formation window."))
  } else if (n_est == 0) {
    # No window could be tested is not the same finding as no window passed,
    # and the sentence below asserts the second. The correction needs
    # OVERLAP_LAG + 2 rebalances before it exists at all.
    message("  -> No window has an estimable overlap correction at this ",
            "rebalance count, so no verdict is reached in either direction. ",
            "The uncorrected t is in the file; nothing here settles it.")
  } else {
    message(glue("  -> No window shows a significant effect in either ",
                 "direction ({n_est} of {nrow(out)} with an estimable ",
                 "correction). The negative streak IC does not survive as a ",
                 "tradeable signal."))
  }

  out
}


# =============================================================================
# 4. EQUITY CURVE VERSUS THE S&P 500
# =============================================================================
# The first three sections answer "does the score rank correctly?" in units of
# alpha. This one answers the question a person actually asks — "would holding
# this have beaten the index?" — in money, and it is built so it can show the
# model LOSING. Q5 (the names the model ranks worst) is carried through as a
# falsification control: if Q5 also beats the benchmark, the ranking is sorting
# on market exposure rather than skill, and the tab says so.
#
# Non-overlapping tranches: rebalance every HOLD_DAYS rather than every
# REBAL_DAYS. The IC sections above deliberately overlap windows to gain
# observations, but overlapping tranches cannot be drawn as one tradeable
# equity curve without double-counting capital.

EQ_COST_BPS <- 10   # round-trip cost per unit turnover, in basis points

# Minimum share of the universe that must have a price before a day counts as
# a day the book can be marked. See the trailing-edge trim in run_equity_curve.
COVERAGE_FLOOR <- 0.80

# How many whole holding periods the significance test uses. PINNED, not
# derived from the data's length.
#
# The composite was built because the answer must not depend on an arbitrary
# grid the rolling price window happens to move. Counting whole blocks out of
# whatever the window currently holds left exactly that defect inside the
# statistic: 561 days divided by 63 is 8.90, so one good week of data ticks the
# count to 9 and the t-statistic moves with it. Fixing the count fixes the
# degrees of freedom too, which is what the published p-value is read against.
# Revisit if PRICE_LOOKBACK_DAYS changes.
EQ_TEST_BLOCKS <- 8L

# Corporate actions are identified and neutralised at ingest by 02_momentum.R,
# but this module reads price_history.csv directly and may be run against a
# file written before that guard existed, so it applies the same test itself.
# Shared so the two can never drift apart.
#
# R/00_utils.R is found the way repo_file() finds the repository root: the
# nearest R/00_utils.R at or above the working directory. That covers the repo
# root in production, tests/testthat under testthat, and R/ or app/ by hand.
# This module's own paths are still relative to the working directory; its
# write = FALSE parameters are what keep fixture runs off the published book.
#
# The guard names every capability this module needs, not just repo_file.
# Guarding on repo_file alone would make the sniff unfailable: anything that
# had already defined repo_file would skip the source, compute_beta would never
# be defined, and resid_or_excess would fall through to its raw-excess branch --
# silently restoring the exact defect the beta-adjusted basis exists to kill,
# and doing it with a green nightly. A capability sniff must test the
# capability it is about to use. See tests/testthat/test-walkforward-basis.R.
if (!exists("repo_file", mode = "function") ||
    !exists("compute_beta", mode = "function") ||
    !exists("corporate_action", mode = "function")) local({
  d <- normalizePath(".", winslash = "/")
  while (!file.exists(file.path(d, "R", "00_utils.R")) && dirname(d) != d) d <- dirname(d)
  if (!file.exists(file.path(d, "R", "00_utils.R")))
    stop("not inside an EdgeScreener checkout: no R/00_utils.R at or above ",
         getwd(), call. = FALSE)
  source(file.path(d, "R", "00_utils.R"))
})

# One clock for every file this module writes, so two outputs from the same run
# carry the same stamp and the app can tell them apart when they do not.
backtest_stamp <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")

equity_stats <- function(r, bench, dates = NULL, periods_per_year = 252) {
  ok <- !is.na(r) & !is.na(bench)
  r <- r[ok]; bench <- bench[ok]
  if (length(r) < 2) return(NULL)
  cum <- cumprod(1 + r)
  # Years from the calendar span where we have dates. Deriving them as
  # length(r)/252 silently inflates CAGR whenever a day is dropped from the
  # series, because the denominator shrinks while the money made does not.
  yrs <- if (!is.null(dates) && length(dates) == length(ok)) {
           d <- dates[ok]
           as.numeric(max(d) - min(d)) / 365.25
         } else length(r) / periods_per_year
  if (!is.finite(yrs) || yrs <= 0) yrs <- length(r) / periods_per_year
  cagr  <- cum[length(cum)]^(1 / yrs) - 1
  vol   <- sd(r) * sqrt(periods_per_year)
  bcum  <- cumprod(1 + bench)
  bcagr <- bcum[length(bcum)]^(1 / yrs) - 1
  beta  <- if (var(bench) > 0) cov(r, bench) / var(bench) else NA_real_
  ex    <- r - bench
  te    <- sd(ex) * sqrt(periods_per_year)
  list(
    total_return = cum[length(cum)] - 1,
    cagr         = cagr,
    vol          = vol,
    # Return over volatility with NO risk-free deduction. Named so, because
    # calling it "Sharpe" while assuming cash pays nothing overstates it.
    return_vol   = if (vol > 0) cagr / vol else NA_real_,
    max_drawdown = min(cum / cummax(cum) - 1),
    beta         = beta,
    tracking_err = te,
    info_ratio   = if (te > 0) (cagr - bcagr) / te else NA_real_,
    excess_cagr  = cagr - bcagr,
    # Daily excess t. Reported for reference only — it divides by sqrt(623)
    # when the strategy makes ~10 independent decisions, so it overstates
    # significance. excess_t_tranche below is the one to quote.
    excess_t     = if (sd(ex) > 0) mean(ex) / (sd(ex) / sqrt(length(ex))) else NA_real_,
    days         = length(r)
  )
}

# Buy and hold one equal-weighted basket for the life of a tranche, letting the
# weights drift. Averaging daily returns cross-sectionally instead would
# silently rebalance to equal weight EVERY day — a different, higher-turnover
# strategy than the one described, and one whose turnover goes uncharged.
tranche_returns <- function(fw, held) {
  fw <- fw %>% filter(symbol %in% held) %>% select(date, symbol, daily_ret)
  if (nrow(fw) == 0) return(NULL)
  wide <- fw %>%
    tidyr::pivot_wider(names_from = symbol, values_from = daily_ret,
                       values_fill = 0) %>%
    arrange(date)
  mat <- as.matrix(wide[, -1, drop = FALSE])
  if (ncol(mat) == 0) return(NULL)
  mat[is.na(mat)] <- 0
  growth <- apply(1 + mat, 2, cumprod)
  if (is.null(dim(growth))) growth <- matrix(growth, nrow = nrow(mat))
  port <- rowMeans(growth)
  tibble(date = wide$date,
         ret  = c(port[1] - 1, port[-1] / port[-length(port)] - 1),
         n    = ncol(mat))
}

# `exclude` / `write` / `robustness` exist for the concentration check at the
# end of this function, which re-enters it once with the two biggest winners
# removed. See the comment there for why that check is the one that matters.
run_equity_curve <- function(price_path = "data/price_history.csv",
                             exclude = character(0), write = TRUE,
                             robustness = TRUE) {
  if (!file.exists(price_path)) {
    message("No price history at ", price_path, " — skipping equity curve.")
    return(invisible(NULL))
  }
  px <- read_csv(price_path, show_col_types = FALSE)
  need <- c("symbol", "date", "daily_ret", "spy_ret", "daily_alpha", "volume")
  if (!all(need %in% names(px))) {
    message("price_history lacks ", paste(setdiff(need, names(px)), collapse = ", "),
            " — skipping equity curve.")
    return(invisible(NULL))
  }

  if (length(exclude)) px <- px %>% filter(!symbol %in% exclude)
  px <- px %>% select(all_of(need)) %>% arrange(symbol, date) %>%
    group_by(symbol) %>% mutate(vol_ratio = volume / lag(volume)) %>% ungroup()

  px$is_ca <- corporate_action(px$daily_ret, px$vol_ratio)
  n_ca <- sum(px$is_ca, na.rm = TRUE)
  if (n_ca > 0) {
    hits <- px[px$is_ca, ] %>% arrange(desc(abs(daily_ret)))
    message(glue("Neutralised {n_ca} corporate-action bars (price and volume ",
                 "moved opposite ways):"))
    for (i in seq_len(min(5, nrow(hits))))
      message(glue("    {hits$symbol[i]} {hits$date[i]}: ",
                   "{round(hits$daily_ret[i] * 100, 1)}% on ",
                   "{round(hits$vol_ratio[i], 2)}x volume"))
    # A split preserves position value, so the correct portfolio return is 0 —
    # not the peer average that deleting the row would implicitly assign.
    px$daily_ret[px$is_ca]   <- 0
    px$daily_alpha[px$is_ca] <- 0 - px$spy_ret[px$is_ca]
  }

  px <- px %>% filter(!is.na(daily_ret), !is.na(spy_ret)) %>% arrange(date, symbol)
  if (nrow(px) == 0) { message("No usable price rows."); return(invisible(NULL)) }

  # A day where most of the universe has no price is not a day the book can be
  # marked. tranche_returns fills a missing cell with 0, which FREEZES that
  # position rather than excluding it, so a thin day quietly dilutes the whole
  # portfolio toward flat instead of failing. 2026-09-22 arrived with 35 of 194
  # symbols — the trailing edge of a pull still landing — and moved the model's
  # measured excess by 0.08pp on its own. Small at one day, unbounded at more,
  # and invisible either way, so it is cut here rather than absorbed downstream.
  #
  # Trailing edge only. A thin day in the middle of the history is a universe
  # that was genuinely smaller then; a thin day at the end is tonight's pull.
  cov <- px %>% count(date, name = "n_sym") %>% arrange(date)
  ref <- stats::median(cov$n_sym)
  trimmed <- as.Date(character(0))
  while (nrow(cov) > 1 && cov$n_sym[nrow(cov)] < COVERAGE_FLOOR * ref) {
    trimmed <- c(trimmed, cov$date[nrow(cov)])
    cov <- cov[-nrow(cov), ]
  }
  if (length(trimmed)) {
    px <- px %>% filter(!(date %in% trimmed))
    message(glue("Dropped {length(trimmed)} trailing day(s) under ",
                 "{round(COVERAGE_FLOOR * 100)}% universe coverage: ",
                 "{paste(format(trimmed), collapse = ', ')}"))
  }

  bench <- px %>% distinct(date, spy_ret) %>% arrange(date)

  dates <- bench$date
  # The composite needs enough history for the LAST calendar to come online
  # (FORMATION_DAYS + HOLD_DAYS) and then two whole blocks on top of that. The
  # old guard admitted FORMATION_DAYS + HOLD_DAYS + 1 days, which is enough for
  # one single-calendar tranche but not for a composite — so a short history
  # did ~95 seconds of work and then returned NULL from the coverage check
  # below with no explanation of why.
  need <- FORMATION_DAYS + HOLD_DAYS + HOLD_DAYS * 2
  if (length(dates) < need) {
    message(glue("Need {need} trading days for a {HOLD_DAYS}-calendar composite, ",
                 "have {length(dates)}."))
    return(invisible(NULL))
  }

  # Every rebalance calendar, not one of them.
  #
  # `starts` used to be a single grid, seq(FORMATION_DAYS + 1, n - 1, by =
  # HOLD_DAYS). That is one arbitrary PHASE of the formation calendar, and the
  # price window rolls: as old days fall off the front, dates[127] moves and
  # every tranche boundary is redrawn. One week of new data moved the bottom
  # quintile from 25.3%/yr to 39.3%/yr and flipped the top-minus-bottom spread
  # from +10.1pp to -5.4pp, on five days of fresh returns. Sweeping all 63
  # phases of one day's data put that spread anywhere between -9.6pp and
  # +40.3pp, standard deviation 12.9pp. The single number was reporting where
  # the grid happened to land at least as much as what the score did.
  #
  # So hold every calendar at once: 1/HOLD_DAYS of capital in each phase, each
  # book still buy-and-hold for HOLD_DAYS, which rebalances 1/HOLD_DAYS of the
  # book per day. This is the standard overlapping-portfolio construction, and
  # unlike a single phase it is a strategy somebody could actually run. The
  # per-phase results are not discarded — they are written out as a published
  # diagnostic, because how much the calendar matters is itself a finding.
  #
  # Cost accounting stays INSIDE each book. Turnover is the overlap between
  # consecutive baskets of the SAME calendar; two different calendars holding
  # different names is not turnover, it is diversification.
  first_ix <- FORMATION_DAYS + 1
  last_ix  <- length(dates) - 1
  message(glue("Equity curve: formation {FORMATION_DAYS}d, hold {HOLD_DAYS}d, ",
               "{HOLD_DAYS} overlapping rebalance calendars, ",
               "{EQ_COST_BPS}bp turnover cost."))

  build_book <- function(starts) {
    legs <- list(); prev_q1 <- character(0); prev_q5 <- character(0)
    for (ix in starts) {
      fm <- px %>% filter(date %in% dates[(ix - FORMATION_DAYS):(ix - 1)]) %>%
        select(date, symbol, daily_alpha, daily_ret, spy_ret)
      scored <- score_formation(fm)
      if (is.null(scored)) next

      scored <- scored %>% mutate(bucket = ntile(desc(score), N_BUCKETS))
      q1 <- scored$symbol[scored$bucket == 1]
      q5 <- scored$symbol[scored$bucket == N_BUCKETS]
      if (length(q1) == 0 || length(q5) == 0) next

      fw_dates <- dates[ix:min(ix + HOLD_DAYS - 1, length(dates))]
      fw <- px %>% filter(date %in% fw_dates)

      leg1 <- tranche_returns(fw, q1)
      leg5 <- tranche_returns(fw, q5)
      # The no-signal control: hold EVERY name the model was choosing among,
      # built the same way the model is. It used to be an equal-weight average
      # recomputed daily, which is a different and cost-free strategy — worth
      # 3.6 points a year against this one, all of it flattering the model's
      # edge over its own universe. A control has to be constructed like the
      # thing it controls for.
      legU <- tranche_returns(fw, scored$symbol)
      if (is.null(leg1) || is.null(leg5) || is.null(legU)) next
      leg <- leg1 %>% rename(model_ret = ret, n_held = n) %>%
        inner_join(leg5 %>% select(date, q5_ret = ret), by = "date") %>%
        inner_join(legU %>% select(date, univ_ret = ret), by = "date")
      if (nrow(leg) == 0) next

      # Charge turnover once, on the first day. Holding a name across a
      # rebalance costs nothing; only the switched fraction does.
      turn1 <- if (length(prev_q1) == 0) 1 else 1 - length(intersect(prev_q1, q1)) / length(q1)
      turn5 <- if (length(prev_q5) == 0) 1 else 1 - length(intersect(prev_q5, q5)) / length(q5)
      leg$model_ret[1] <- leg$model_ret[1] - turn1 * EQ_COST_BPS / 10000
      leg$q5_ret[1]    <- leg$q5_ret[1]    - turn5 * EQ_COST_BPS / 10000

      prev_q1 <- q1; prev_q5 <- q5
      leg$tranche <- length(legs) + 1L
      legs[[length(legs) + 1]] <- leg
    }
    if (length(legs) == 0) NULL else bind_rows(legs)
  }

  books <- list()
  for (p in seq_len(HOLD_DAYS) - 1L) {
    bk <- build_book(seq(first_ix + p, last_ix, by = HOLD_DAYS))
    if (!is.null(bk)) books[[length(books) + 1]] <- bk %>% mutate(phase = p)
  }
  if (length(books) == 0) { message("No tranches produced."); return(invisible(NULL)) }
  all_legs <- bind_rows(books)

  # The composite: average the books that are live on each date.
  #
  # Only dates where EVERY calendar is live. The last book comes online at
  # index FORMATION_DAYS + HOLD_DAYS, so earlier dates average over fewer books
  # and are noisier than the rest by construction — mixing them in would make
  # the start of the curve look more volatile than the strategy actually is.
  # Against HOLD_DAYS, not length(books). If a calendar silently produced no
  # legs at all, length(books) shrinks to match and every date still looks
  # "fully covered" — the curve would quietly be built from 62 calendars while
  # claiming 63.
  if (length(books) != HOLD_DAYS)
    message(glue("WARNING: {HOLD_DAYS - length(books)} of {HOLD_DAYS} calendars ",
                 "produced no tranches; the composite is built from {length(books)}."))
  active <- all_legs %>% count(date, name = "n_books")
  full_dates <- active$date[active$n_books == length(books)]
  if (length(full_dates) < HOLD_DAYS * 2) {
    message(glue("Only {length(full_dates)} dates have all {length(books)} calendars ",
                 "live — need {HOLD_DAYS * 2} for a composite. Skipping."))
    return(invisible(NULL))
  }
  comp <- all_legs %>% filter(date %in% full_dates) %>%
    group_by(date) %>%
    summarize(model_ret = mean(model_ret), q5_ret = mean(q5_ret),
              univ_ret  = mean(univ_ret),  n_held = mean(n_held),
              n_books   = dplyr::n(), .groups = "drop") %>%
    arrange(date)

  curve <- comp %>%
    inner_join(bench, by = "date") %>%
    mutate(
      # Non-overlapping blocks, for the significance test below.
      #
      # NOT because the daily t is inflated. This file used to claim the daily
      # figure "counts all 623 days as separate evidence when each 63-day hold
      # is one decision", implying a sqrt(623/10) ~ 7.9x overstatement. That is
      # wrong, and an adversarial review caught it. Holding the same names does
      # not make today's return predict tomorrow's: overlap creates dependence
      # between overlapping 63-DAY returns, not within the daily series. And
      # under i.i.d. daily returns the two statistics are algebraically the
      # same — mean*sqrt(T)/sd either way — so there was never a factor to
      # correct. Measured on this curve: acf(1) = -0.02, Newey-West variance
      # inflation 0.70, and the block t comes out HIGHER than the daily t
      # (2.21 against 1.96), not eight times lower.
      #
      # Blocks are kept because they are robust to within-block dependence if
      # it ever appears, and because one holding period is the honest unit to
      # count when describing the sample. The real constraint is the sample
      # itself: about two and a half years.
      # Assigned below, anchored to the most recent data.
      block     = NA_integer_,
      model_cum = cumprod(1 + model_ret),
      q5_cum    = cumprod(1 + q5_ret),
      spy_cum   = cumprod(1 + spy_ret),
      univ_cum  = cumprod(1 + univ_ret),
      # Where the model actually loses. Both lines can rise together and hide a
      # long stretch of underperformance.
      rel_cum   = model_cum / spy_cum,
      model_dd  = model_cum / cummax(model_cum) - 1,
      spy_dd    = spy_cum   / cummax(spy_cum)   - 1
    )

  m  <- equity_stats(curve$model_ret, curve$spy_ret, curve$date)
  q5 <- equity_stats(curve$q5_ret,    curve$spy_ret, curve$date)
  b  <- equity_stats(curve$spy_ret,   curve$spy_ret, curve$date)
  u  <- equity_stats(curve$univ_ret,  curve$spy_ret, curve$date)

  # Only whole blocks count: a part-block measures a shorter holding period and
  # is not comparable to the others.
  # Anchored to the END of the sample. Blocks used to be laid from row 1, which
  # both let the count drift with the window and threw away the most RECENT
  # part-block — testing the oldest 504 days and discarding the newest 57.
  n_blocks <- min(EQ_TEST_BLOCKS, nrow(curve) %/% HOLD_DAYS)
  if (n_blocks < EQ_TEST_BLOCKS)
    message(glue("Only {n_blocks} whole holding periods available, ",
                 "wanted {EQ_TEST_BLOCKS} — the t-statistic is on thinner evidence."))
  if (n_blocks >= 2) {
    rows <- utils::tail(seq_len(nrow(curve)), n_blocks * HOLD_DAYS)
    curve$block[rows] <- ((seq_along(rows) - 1L) %/% HOLD_DAYS) + 1L
  }
  whole <- sort(unique(curve$block[!is.na(curve$block)]))
  tranche_t <- function(col, vs = "spy_ret") {
    if (length(whole) < 2) return(NA_real_)
    per <- curve %>% filter(!is.na(block), block %in% whole) %>% group_by(block) %>%
      summarize(ex = prod(1 + .data[[col]]) / prod(1 + .data[[vs]]) - 1,
                .groups = "drop")
    if (nrow(per) < 2 || sd(per$ex) == 0) return(NA_real_)
    mean(per$ex) / (sd(per$ex) / sqrt(nrow(per)))
  }
  m$excess_t_tranche  <- tranche_t("model_ret")
  q5$excess_t_tranche <- tranche_t("q5_ret")
  b$excess_t_tranche  <- NA_real_
  u$excess_t_tranche  <- tranche_t("univ_ret")
  for (s in c("m", "q5", "b", "u")) assign(s, `[[<-`(get(s), "n_decisions", length(whole)))

  # The significance figure that actually matches the claim.
  #
  # Every t above is measured against SPY, but this page's own argument is that
  # the no-signal universe is the right baseline — most of the gap to the index
  # is the candidate list, not the score. So the question "does the score add
  # anything" has to be asked against the universe leg, which is also the more
  # powerful test, because both legs carry the same market exposure and the
  # pairing cancels it for free. Measured on this curve the answer is t ~ 1.2
  # against the universe while it is ~2.2 against the index. Reporting only the
  # second would be answering the easier question.
  ann <- function(r) if (!length(r)) NA_real_ else prod(1 + r)^(252 / length(r)) - 1
  daily_t <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 3 || sd(x) == 0) return(NA_real_)
    mean(x) / (sd(x) / sqrt(length(x)))
  }
  # Newey-West Bartlett variance inflation, published so a reader can see for
  # themselves how large the overlap correction is. It is about 1.0 — which is
  # why the "daily t is inflated eightfold" claim this file used to make was
  # wrong.
  # nw_vif() is now defined at file scope; see the note beside the constants.
  ex_u  <- curve$model_ret - curve$univ_ret
  vif_u <- nw_vif(ex_u)
  # Beta-adjusted: the long-model / short-universe spread still carries net
  # market exposure, because the model's beta exceeds the universe's. The
  # intercept of that spread on the index is the part neither explains.
  fit_u <- stats::lm(ex_u ~ curve$spy_ret)
  edge_beta_adj <- unname(stats::coef(fit_u)[1]) * 252

  m$edge_vs_univ_cagr     <- m$cagr - u$cagr
  m$edge_vs_univ_t         <- daily_t(ex_u)
  m$edge_vs_univ_t_tranche <- tranche_t("model_ret", vs = "univ_ret")
  # max(v, 1): a divisor below 1 MAGNIFIES the statistic, and nothing that reads
  # these columns treats the correction as two-directional -- the page calls the
  # uncorrected figure "an upper bound on the true significance". Shipped on
  # 2026-12-02: nw_vif_vs_spy was 0.6892, which turned an excess_t of 2.0017
  # into an excess_t_nw of 2.4111 published under the name Newey-West, a 1.20x
  # magnification. That book also published t_crit_95 = 2.3646 at 7 degrees of
  # freedom, so the inflation carried the figure across the 95% bar that the raw
  # statistic does not clear. The measured ratio is still published, unfloored,
  # beside it.
  # Braced, and the `else` kept on the same line as its `if`. A leading `else`
  # at the start of a line is a parse error wherever the block is lifted out
  # and evaluated on its own, which test-overlap-correction.R now does to
  # execute these two assignments rather than grep for them.
  m$edge_vs_univ_t_nw      <- {
    if (is.na(vif_u)) NA_real_ else daily_t(ex_u) / sqrt(max(vif_u, 1))
  }
  m$edge_vs_univ_beta_adj  <- edge_beta_adj
  m$nw_vif_vs_univ         <- vif_u
  m$nw_vif_vs_spy          <- nw_vif(curve$model_ret - curve$spy_ret)
  m$excess_t_nw            <- {
    v <- m$nw_vif_vs_spy
    if (is.na(v)) NA_real_
    else daily_t(curve$model_ret - curve$spy_ret) / sqrt(max(v, 1))
  }

  # Same annualisation as the per-calendar sweep below, so the composite can be
  # drawn against that cloud without a convention shift between them. The
  # headline cagr uses equity_stats' calendar-day basis; mixing the two on one
  # chart put the composite marker a fifth of a point off where it belongs,
  # which is precisely the "the composite must BE the average of what is
  # printed beside it" property this rebuild exists to establish.
  # The effect size on the window the t-statistic ACTUALLY tests.
  #
  # The headline cagr spans every day of the composite; the t spans only the
  # whole holding periods. They are different quantities, and the page used to
  # print them in one sentence as though the second tested the first — "+13.4
  # points a year with a t-statistic of 1.1", where 1.1 is the t of a +17.6pp
  # effect. Both are now published so the pairing on the page can be honest.
  tested <- curve %>% filter(!is.na(block))
  m$n_tested_days          <- nrow(tested)
  m$excess_cagr_tested     <- if (!nrow(tested)) NA_real_ else
    ann(tested$model_ret) - ann(tested$spy_ret)
  m$edge_vs_univ_cagr_tested <- if (!nrow(tested)) NA_real_ else
    ann(tested$model_ret) - ann(tested$univ_ret)

  # p-values, at the degrees of freedom this sample actually has. With
  # EQ_TEST_BLOCKS periods the two-sided 5% bar is t = 2.365, not 2 — a reader
  # told "t of about 2, against a conventional bar of 2" concludes "just
  # significant" when the truth is p = 0.09. A p-value cannot be misread that
  # way, and it carries the degrees of freedom with it.
  dfree <- length(whole) - 1L
  pv <- function(t) if (is.na(t) || dfree < 1) NA_real_ else
    2 * stats::pt(-abs(t), dfree)
  m$df_tranche            <- dfree
  m$t_crit_95             <- if (dfree < 1) NA_real_ else stats::qt(0.975, dfree)
  m$excess_p_tranche      <- pv(m$excess_t_tranche)
  m$edge_vs_univ_p_tranche <- pv(m$edge_vs_univ_t_tranche)

  # One definition of alpha, not two.
  #
  # The page computed its headline "return not explained by market exposure" as
  # cagr - beta * spy_cagr (+19.7pp) while computing the universe-relative
  # figure from a regression intercept (+9.1pp). Two estimators four paragraphs
  # apart, differing by 3.1pp on the same series. The regression is the right
  # one and it is already used for the universe leg, so the SPY leg adopts it.
  fit_s <- stats::lm(I(curve$model_ret - curve$spy_ret) ~ curve$spy_ret)
  m$alpha_vs_spy   <- unname(stats::coef(fit_s)[1]) * 252
  m$alpha_vs_spy_t <- {
    co <- summary(fit_s)$coefficients
    if (nrow(co) < 1 || ncol(co) < 3) NA_real_ else unname(co[1, 3])
  }

  m$composite_top_ann    <- ann(curve$model_ret)
  m$composite_bottom_ann <- ann(curve$q5_ret)
  m$composite_univ_ann   <- ann(curve$univ_ret)

  # Leave-one-period-out. With only a handful of independent periods a single
  # good quarter can carry the entire result, and a reader is owed that rather
  # than a point estimate that quietly depends on it.
  blk_u <- curve %>% filter(!is.na(block), block %in% whole) %>% group_by(block) %>%
    summarize(ex = prod(1 + model_ret) / prod(1 + univ_ret) - 1, .groups = "drop")
  m$edge_vs_univ_jack_min <- if (nrow(blk_u) < 3) NA_real_ else
    min(vapply(seq_len(nrow(blk_u)), function(i) mean(blk_u$ex[-i]), numeric(1)))
  m$edge_vs_univ_top_block_share <- if (nrow(blk_u) < 2 || sum(blk_u$ex) <= 0)
    NA_real_ else max(blk_u$ex) / sum(blk_u$ex)

  # The BLOCK boundaries have a phase too. Reporting one alignment's t would
  # reproduce, inside the significance figure, exactly the arbitrary-grid
  # problem the curve was just rebuilt to remove.
  align_t <- function(num, den) {
    out <- vapply(seq_len(HOLD_DAYS) - 1L, function(off) {
      # Each alignment ends `off` days earlier and then takes the same number
      # of whole blocks, so every one is measured on n_blocks periods. Laying
      # blocks from row 1 instead gave 8 periods at some offsets and 9 at
      # others, which compares t-statistics on different degrees of freedom.
      avail <- nrow(curve) - off
      if (avail < n_blocks * HOLD_DAYS) return(NA_real_)
      i  <- utils::tail(seq_len(avail), n_blocks * HOLD_DAYS)
      bl <- ((seq_along(i) - 1L) %/% HOLD_DAYS) + 1L
      per <- tapply(i, bl, function(j)
        prod(1 + curve[[num]][j]) / prod(1 + curve[[den]][j]) - 1)
      if (length(per) < 2 || stats::sd(per) == 0) return(NA_real_)
      mean(per) / (stats::sd(per) / sqrt(length(per)))
    }, numeric(1))
    out[is.finite(out)]
  }
  at_spy <- align_t("model_ret", "spy_ret")
  at_u   <- align_t("model_ret", "univ_ret")
  m$excess_t_align_min       <- if (!length(at_spy)) NA_real_ else min(at_spy)
  m$excess_t_align_max       <- if (!length(at_spy)) NA_real_ else max(at_spy)
  m$edge_vs_univ_t_align_min <- if (!length(at_u))   NA_real_ else min(at_u)
  m$edge_vs_univ_t_align_max <- if (!length(at_u))   NA_real_ else max(at_u)

  # The universe leg gets its own regression intercept, because the page
  # compares the two. It used to divide a shortcut (u_cagr - u_beta*b_cagr)
  # by the model's regression intercept and print the ratio — two different
  # estimators over one division, which moved the printed share by five points.
  fit_u_spy <- stats::lm(I(curve$univ_ret - curve$spy_ret) ~ curve$spy_ret)
  u_alpha_vs_spy <- unname(stats::coef(fit_u_spy)[1]) * 252

  for (s in c("q5", "b", "u")) {
    o <- get(s)
    for (f in c("n_tested_days", "excess_cagr_tested", "edge_vs_univ_cagr_tested",
                "df_tranche", "t_crit_95", "excess_p_tranche",
                "edge_vs_univ_p_tranche", "alpha_vs_spy", "alpha_vs_spy_t",
                "edge_vs_univ_cagr", "edge_vs_univ_t", "edge_vs_univ_t_tranche",
                "edge_vs_univ_t_nw", "edge_vs_univ_beta_adj",
                "nw_vif_vs_univ", "nw_vif_vs_spy", "excess_t_nw",
                "composite_top_ann", "composite_bottom_ann", "composite_univ_ann",
                "edge_vs_univ_jack_min", "edge_vs_univ_top_block_share",
                "excess_t_align_min", "excess_t_align_max",
                "edge_vs_univ_t_align_min", "edge_vs_univ_t_align_max"))
      o[[f]] <- NA_real_
    assign(s, o)
  }
  u$alpha_vs_spy <- u_alpha_vs_spy   # after the blanking loop, not before

  # The per-calendar diagnostic. This is the spread the old single-phase number
  # was silently drawing one sample from, so it belongs on the page.
  sweep <- all_legs %>%
    # Restricted to the composite's own dates, so each calendar is measured over
    # exactly the window the headline covers. Letting every phase run over its
    # own longer span made the spread a comparison of different windows as much
    # as of different calendars, and the composite was then not the average of
    # the numbers printed beside it.
    filter(date %in% full_dates) %>%
    inner_join(bench, by = "date") %>%
    group_by(phase) %>%
    summarize(n_tranches = dplyr::n_distinct(tranche), days = dplyr::n(),
              top = ann(model_ret), bottom = ann(q5_ret),
              univ = ann(univ_ret), spy = ann(spy_ret), .groups = "drop") %>%
    mutate(spread = top - bottom, edge_vs_univ = top - univ, excess = top - spy) %>%
    arrange(phase)

  ca_in_window <- sum(px$is_ca & px$date >= min(curve$date) &
                        px$date <= max(curve$date), na.rm = TRUE)

  stats <- bind_rows(
    tibble(series = "model", label = "Model (top quintile)",    !!!m),
    tibble(series = "q5",    label = "Model (bottom quintile)", !!!q5),
    tibble(series = "univ",  label = "Universe, equal weight (no signal)", !!!u),
    tibble(series = "spy",   label = "S&P 500 (SPY)",           !!!b)
  ) %>%
    mutate(tranches = nrow(dplyr::distinct(all_legs, phase, tranche)),
           # Explicit, rather than leaving the page to infer the sample size
           # from `tranches` (which counts every basket across every calendar,
           # ~630) or from `phases` (63). Neither is the independent-evidence
           # count, and printing either beside a t-statistic would overstate
           # the sample by a factor of 60 or more.
           n_independent_blocks = length(whole),
           cost_bps = EQ_COST_BPS,
           corporate_actions_neutralised = ca_in_window,
           start_date = min(curve$date), end_date = max(curve$date),
           # Calendar-sensitivity diagnostic, identical on every row the way
           # tranches and cost_bps already are. These are NOT a confidence
           # interval: they measure how much the rebalance calendar moves the
           # answer, not sampling error. The 63 calendars share nearly all of
           # the same underlying returns, so sd/sqrt(63) would be meaningless.
           phases                 = length(books),
           phase_model_cagr_min   = min(sweep$top),
           phase_model_cagr_med   = stats::median(sweep$top),
           phase_model_cagr_max   = max(sweep$top),
           phase_spread_min       = min(sweep$spread),
           phase_spread_med       = stats::median(sweep$spread),
           phase_spread_max       = max(sweep$spread),
           phase_top_beats_bottom = mean(sweep$spread > 0),
           phase_beats_univ       = mean(sweep$edge_vs_univ > 0))

  # Does the edge survive deleting the biggest winners?
  #
  # This is the check that matters most, because the candidate list was not
  # assembled neutrally. 68 of the 195 names sit in a block whose own comment
  # says they exist to "make the Unicorn screen meaningful", chosen in August
  # 2026 — with hindsight. The largest total return in the file is in that
  # block. Whichever two names currently top the list, they sit on BOTH sides
  # of model-minus-universe, so which side they move more is an empirical
  # question rather than something to reason about.
  #
  # Deliberately NOT summarised here. This comment used to record that removal
  # raised the edge, naming QBTS and RGTI — four days later the pair was QBTS
  # and HOOD and removal lowered it instead, and the page carried the stale
  # conclusion for nineteen days. The whole point of re-running it nightly is
  # that the answer moves, so the answer lives in the output, not in prose.
  ex_top2 <- NA_real_; ex_top2_names <- NA_character_; ex_top2_win <- NA_real_
  if (robustness && !length(exclude)) {
    growth <- px %>% filter(!is.na(daily_ret)) %>% group_by(symbol) %>%
      summarize(g = prod(1 + daily_ret), .groups = "drop") %>% arrange(desc(g))
    drop2 <- utils::head(growth$symbol, 2)
    if (length(drop2) == 2) {
      alt <- tryCatch(
        run_equity_curve(price_path, exclude = drop2, write = FALSE,
                         robustness = FALSE),
        error = function(e) NULL)
      if (!is.null(alt)) {
        a <- alt$stats[alt$stats$series == "model", ]
        ex_top2       <- a$edge_vs_univ_cagr[1]
        ex_top2_win   <- mean(alt$sweep$spread > 0)
        ex_top2_names <- paste(drop2, collapse = ", ")
      }
    }
  }
  # Carried on every row, the way tranches and cost_bps already are.
  stats$edge_vs_univ_ex_top2       <- ex_top2
  stats$edge_vs_univ_ex_top2_win   <- ex_top2_win
  stats$edge_vs_univ_ex_top2_names <- ex_top2_names
  stats$generated_at               <- backtest_stamp()

  if (write) {
    write_csv(curve %>% select(date, block, n_books, model_ret, q5_ret, spy_ret,
                               univ_ret, model_cum, q5_cum, spy_cum, univ_cum,
                               rel_cum, model_dd, spy_dd, n_held),
              "data/backtest_equity.csv")
    write_csv(stats, "data/backtest_equity_stats.csv")
    write_csv(sweep, "data/backtest_phase_sweep.csv")
  }

  message(glue("\nGrowth of $1, {min(curve$date)} to {max(curve$date)} ({m$days} days, ",
               "{length(books)} overlapping calendars):"))
  message(glue("  Model Q1  {round(m$cagr * 100, 1)}%/yr  maxDD {round(m$max_drawdown * 100, 1)}%  ",
               "beta {round(m$beta, 2)}  excess t {round(m$excess_t, 2)}"))
  message(glue("  S&P 500   {round(b$cagr * 100, 1)}%/yr  maxDD {round(b$max_drawdown * 100, 1)}%"))
  message(glue("  Universe  {round(u$cagr * 100, 1)}%/yr  (equal weight, NO signal)"))
  message(glue("  Model Q5  {round(q5$cagr * 100, 1)}%/yr  (falsification control)"))
  message(glue("  Excess t over {length(whole)} independent holding periods: ",
               "{round(m$excess_t_tranche, 2)} vs the index ",
               "(daily {round(m$excess_t, 2)}, Newey-West {round(m$excess_t_nw, 2)}, ",
               "measured variance ratio {round(m$nw_vif_vs_spy, 2)}",
               # Without this the three numbers do not reconcile: the reader
               # divides by sqrt(ratio) and gets a different figure from the one
               # printed beside it.
               "{if (!is.na(m$nw_vif_vs_spy) && m$nw_vif_vs_spy < 1) ",
               "' -- below 1, so no deflation was applied' else ''})"))
  # The figure that answers the claim the page actually makes.
  message(glue("  Against its OWN UNIVERSE: {round(m$edge_vs_univ_cagr * 100, 1)}pp/yr ",
               "({round(m$edge_vs_univ_beta_adj * 100, 1)}pp beta-adjusted), ",
               "t {round(m$edge_vs_univ_t_tranche, 2)} over {length(whole)} periods ",
               "(daily {round(m$edge_vs_univ_t, 2)}, NW {round(m$edge_vs_univ_t_nw, 2)})"))
  if (!is.na(ex_top2))
    message(glue("  Dropping the two biggest winners ({ex_top2_names}): edge over ",
                 "universe {round(ex_top2 * 100, 1)}pp/yr vs ",
                 "{round(m$edge_vs_univ_cagr * 100, 1)}pp with them, top beats bottom in ",
                 "{round(ex_top2_win * 100)}% of calendars."))
  message(glue("  Calendar sweep: top quintile {round(min(sweep$top) * 100, 1)}% to ",
               "{round(max(sweep$top) * 100, 1)}%/yr across {nrow(sweep)} calendars; ",
               "top beat bottom in {sum(sweep$spread > 0)}/{nrow(sweep)}, ",
               "beat its universe in {sum(sweep$edge_vs_univ > 0)}/{nrow(sweep)}."))
  if (!is.na(u$excess_cagr) && u$excess_cagr > 0)
    message(glue("  NOTE: holding the whole universe with no signal beat the index by ",
                 "{round(u$excess_cagr * 100, 1)}pp/yr. That much of the model's edge is ",
                 "the candidate list, not the score."))
  if (!is.na(q5$excess_cagr) && q5$excess_cagr > 0)
    message("  NOTE: the bottom quintile also beat the index — the ranking is ",
            "sorting substantially on market exposure, not skill.")

  list(curve = curve, stats = stats, sweep = sweep)
}

if (!exists("SOURCED_BY_MASTER")) {
  backtest_results   <- run_backtest()
  component_results  <- run_component_diagnostic()
  reversal_results   <- run_reversal_test()
  equity_results     <- run_equity_curve()
}
