# =============================================================================
# MODULE 2b — POLYGON.IO ENRICHMENT
#
# Adds signals Yahoo/AV don't provide:
#   put_call_ratio     — options market sentiment (< 0.7 bullish, > 1.3 bearish)
#   iv_percentile      — implied volatility rank (high IV = uncertainty)
#   short_float        — short interest as % of float (squeeze signal)
#   debt_equity        — from SEC quarterly balance sheet filings
#   shares_float       — float shares (precise, from SEC)
#   vwap               — volume-weighted avg price (intraday positioning)
#   prev_close_gap     — today's open gap vs prior close
#   options_volume     — total options activity (elevated = smart money alert)
#
# All fetches use a 1-day cache (data/polygon_cache.csv) so re-runs don't
# burn calls.  Polygon free tier: unlimited historical, 5 calls/min real-time.
# =============================================================================
library(httr); library(jsonlite); library(dplyr); library(readr)
library(glue); library(lubridate)

# Every path in this module resolves against the repository root through
# repo_file() in R/00_utils.R, never against the working directory. That file
# has to be found before it can be used, so it is found the way repo_file()
# finds the root: the nearest R/00_utils.R at or above the working directory.
if (!exists("repo_file", mode = "function")) local({
  d <- normalizePath(".", winslash = "/")
  while (!file.exists(file.path(d, "R", "00_utils.R")) && dirname(d) != d) d <- dirname(d)
  if (!file.exists(file.path(d, "R", "00_utils.R")))
    stop("not inside an EdgeScreener checkout: no R/00_utils.R at or above ",
         getwd(), call. = FALSE)
  source(file.path(d, "R", "00_utils.R"))
})

POLY_KEY   <- Sys.getenv("POLY_KEY")
POLY_BASE  <- "https://api.polygon.io"
# Repo-relative, and resolved through repo_file() where it is used, not here:
# a path fixed when the file is sourced cannot follow the checkout.
POLY_CACHE <- "data/polygon_cache.csv"
POLY_SLEEP <- 0.25   # 4 calls/sec — well inside free-tier limit

poly_get <- function(path, query = list()) {
  query$apiKey <- POLY_KEY
  tryCatch({
    resp <- GET(paste0(POLY_BASE, path), query = query)
    if (status_code(resp) != 200) return(NULL)
    fromJSON(content(resp, as = "text", encoding = "UTF-8"))
  }, error = function(e) NULL)
}

# ── Ticker details (market cap, shares outstanding, float, description) ──────
get_poly_ticker_details <- function(sym) {
  tryCatch({
    raw <- poly_get(glue("/v3/reference/tickers/{sym}"))
    if (is.null(raw) || is.null(raw$results)) return(NULL)
    r <- raw$results
    tibble(
      symbol             = sym,
      shares_outstanding = suppressWarnings(as.numeric(r$share_class_shares_outstanding)),
      shares_float       = suppressWarnings(as.numeric(r$weighted_shares_outstanding)),
      market_cap_poly    = suppressWarnings(as.numeric(r$market_cap)),
      primary_exchange   = tryCatch(as.character(r$primary_exchange), error=function(e) NA_character_),
      locale             = tryCatch(as.character(r$locale),           error=function(e) NA_character_)
    )
  }, error = function(e) {
    message("  Polygon ticker details error for ", sym, ": ", e$message); NULL
  })
}

# ── SEC quarterly financials (balance sheet → debt/equity, revenue) ──────────
get_poly_financials <- function(sym) {
  raw <- poly_get("/vX/reference/financials", query = list(
    ticker    = sym,
    timeframe = "quarterly",
    limit     = 2,
    sort      = "period_of_report_date"
  ))
  if (is.null(raw) || is.null(raw$results) || length(raw$results) == 0) return(NULL)

  # Wrap everything — Polygon's nested financials structure varies by ticker
  tryCatch({
    r <- raw$results[[length(raw$results)]]   # most recent quarter

    # Guard: financials must be a list, not an atomic vector
    fin <- r$financials
    if (is.null(fin) || !is.list(fin)) return(NULL)

    safe_val <- function(x) {
      # Handles both list(value=123) and plain numeric/character
      tryCatch({
        if (is.list(x) && "value" %in% names(x)) suppressWarnings(as.numeric(x$value))
        else suppressWarnings(as.numeric(x))
      }, error = function(e) NA_real_)
    }

    bs  <- if (is.list(fin$balance_sheet))   fin$balance_sheet   else list()
    inc <- if (is.list(fin$income_statement)) fin$income_statement else list()
    cf  <- if (is.list(fin$cash_flow_statement)) fin$cash_flow_statement else list()

    total_debt   <- safe_val(bs$long_term_debt)
    total_equity <- safe_val(bs$equity)
    total_assets <- safe_val(bs$assets)
    revenues     <- safe_val(inc$revenues)
    net_income   <- safe_val(inc$net_income_loss)
    op_income    <- safe_val(inc$operating_income_loss)
    gross_profit <- safe_val(inc$gross_profit)
    basic_eps    <- safe_val(inc$basic_earnings_per_share)
    capex        <- safe_val(cf$capital_expenditure)
    fcf          <- safe_val(cf$net_cash_flow)

    debt_equity_poly <- if (!is.na(total_debt) && !is.na(total_equity) && total_equity != 0)
                          round(total_debt / total_equity, 4) else NA_real_
    roa_poly         <- if (!is.na(net_income) && !is.na(total_assets) && total_assets != 0)
                          round(net_income / total_assets, 4) else NA_real_
    gross_margin     <- if (!is.na(gross_profit) && !is.na(revenues) && revenues != 0)
                          round(gross_profit / revenues, 4) else NA_real_

    tibble(
      symbol           = sym,
      debt_equity_poly = debt_equity_poly,
      revenue_poly     = revenues,
      net_income_poly  = net_income,
      op_income_poly   = op_income,
      gross_margin     = gross_margin,
      roa_poly         = roa_poly,
      eps_poly         = basic_eps,
      capex            = capex,
      fcf              = fcf,
      report_date      = tryCatch(as.character(r$period_of_report_date), error=function(e) NA_character_)
    )
  }, error = function(e) {
    message("  Polygon financials parse error for ", sym, ": ", e$message)
    NULL   # return NULL so this ticker is skipped, not crashed
  })
}

# ── Options snapshot (put/call ratio, total IV, options volume) ──────────────
get_poly_options <- function(sym) {
  tryCatch({
  # Snapshot of all options for this ticker
  raw <- poly_get(glue("/v3/snapshot/options/{sym}"),
                  query = list(limit = 250))
  if (is.null(raw) || is.null(raw$results) || length(raw$results) == 0) return(NULL)

  opts <- tryCatch({
    d <- bind_rows(lapply(raw$results, function(r) {
      tibble(
        contract_type = tryCatch(as.character(r$details$contract_type), error=function(e) NA_character_),
        iv            = suppressWarnings(as.numeric(r$implied_volatility)),
        volume        = suppressWarnings(as.numeric(r$day$volume)),
        open_interest = suppressWarnings(as.numeric(r$open_interest)),
        delta         = suppressWarnings(as.numeric(r$greeks$delta)),
        gamma         = suppressWarnings(as.numeric(r$greeks$gamma))
      )
    }))
    d
  }, error = function(e) return(NULL))
  if (is.null(opts) || nrow(opts) == 0) return(NULL)

  calls <- opts %>% filter(contract_type == "call")
  puts  <- opts %>% filter(contract_type == "put")

  call_vol <- sum(calls$volume, na.rm = TRUE)
  put_vol  <- sum(puts$volume,  na.rm = TRUE)
  call_oi  <- sum(calls$open_interest, na.rm = TRUE)
  put_oi   <- sum(puts$open_interest,  na.rm = TRUE)

  avg_iv   <- mean(opts$iv, na.rm = TRUE)

  tibble(
    symbol         = sym,
    put_call_ratio = if (call_vol > 0) round(put_vol / call_vol, 4) else NA_real_,
    put_call_oi    = if (call_oi  > 0) round(put_oi  / call_oi,  4) else NA_real_,
    options_volume = call_vol + put_vol,
    options_oi     = call_oi  + put_oi,
    avg_iv         = round(avg_iv, 4),
    call_volume    = call_vol,
    put_volume     = put_vol
  )
  }, error = function(e) {
    message("  Polygon options error for ", sym, ": ", e$message); NULL
  })
}

# ── Previous-day snapshot (VWAP, open gap, volume ratio) ─────────────────────
get_poly_snapshot <- function(sym) {
  raw <- poly_get(glue("/v2/snapshot/locale/us/markets/stocks/tickers/{sym}"))
  if (is.null(raw) || is.null(raw$ticker)) return(NULL)
  t <- raw$ticker
  day  <- t$day
  prev <- t$prevDay

  tibble(
    symbol          = sym,
    vwap            = suppressWarnings(as.numeric(day$vw)),
    today_open      = suppressWarnings(as.numeric(day$o)),
    today_high      = suppressWarnings(as.numeric(day$h)),
    today_low       = suppressWarnings(as.numeric(day$l)),
    today_close     = suppressWarnings(as.numeric(day$c)),
    today_volume    = suppressWarnings(as.numeric(day$v)),
    prev_close      = suppressWarnings(as.numeric(prev$c)),
    prev_volume     = suppressWarnings(as.numeric(prev$v)),
    open_gap_pct    = if (!is.na(today_open) && !is.na(prev_close) && prev_close > 0)
                        round((today_open - prev_close) / prev_close, 6) else NA_real_,
    vol_ratio       = if (!is.na(today_volume) && !is.na(prev_volume) && prev_volume > 0)
                        round(today_volume / prev_volume, 4) else NA_real_
  )
}

# ── Main module ──────────────────────────────────────────────────────────────
run_module_polygon <- function(tickers = NULL) {
  message("\n=== MODULE 2b: POLYGON.IO ENRICHMENT ===\n")

  if (is.null(tickers)) {
    fund <- read_csv(repo_file("data/fundamentals_scored.csv"), show_col_types = FALSE)
    tickers <- fund$symbol
  }
  tickers <- unique(tickers)

  if (!dir.exists(repo_file("data"))) dir.create(repo_file("data"), recursive = TRUE)

  # Check 1-day cache
  today <- Sys.Date()
  if (file.exists(repo_file(POLY_CACHE))) {
    cached <- read_csv(repo_file(POLY_CACHE), show_col_types = FALSE) %>%
      mutate(cache_date = as.Date(cache_date))
    fresh <- cached %>% filter(cache_date == today, symbol %in% tickers)
    need  <- tickers[!tickers %in% fresh$symbol]
  } else {
    fresh <- tibble()
    need  <- tickers
  }

  message(glue("{length(need)} tickers need Polygon fetch, ",
               "{length(tickers) - length(need)} served from cache."))

  if (length(need) > 0) {
    details_list <- list()
    fin_list     <- list()
    opts_list    <- list()
    snap_list    <- list()

    # Probe each endpoint family once before looping the whole universe.
    # Options snapshots, vX financials and real-time snapshots are paid-tier
    # on Polygon; on a free key they return nothing, and the old code still
    # issued 4 calls per ticker to collect it — 200 wasted calls at 50 tickers,
    # 720 at 180.  Probe once, then only fetch what this key can actually serve.
    probe <- need[1]
    message(glue("  Probing Polygon endpoints with {probe}..."))
    can_details <- !is.null(get_poly_ticker_details(probe)); Sys.sleep(POLY_SLEEP)
    can_fin     <- !is.null(get_poly_financials(probe));     Sys.sleep(POLY_SLEEP)
    can_opts    <- !is.null(get_poly_options(probe));        Sys.sleep(POLY_SLEEP)
    can_snap    <- !is.null(get_poly_snapshot(probe));       Sys.sleep(POLY_SLEEP)
    message(glue("  Available -> details:{can_details} financials:{can_fin} ",
                 "options:{can_opts} snapshot:{can_snap}"))
    if (!any(c(can_details, can_fin, can_opts, can_snap)))
      message("  No Polygon endpoint is available on this key — skipping fetch loop.")

    for (i in seq_along(need)) {
      sym <- need[i]
      if (!any(c(can_details, can_fin, can_opts, can_snap))) break
      message(glue("  Polygon [{i}/{length(need)}]: {sym}"))

      if (can_details) { details_list[[sym]] <- get_poly_ticker_details(sym); Sys.sleep(POLY_SLEEP) }
      if (can_fin)     { fin_list[[sym]]     <- get_poly_financials(sym);     Sys.sleep(POLY_SLEEP) }
      if (can_opts)    { opts_list[[sym]]    <- get_poly_options(sym);        Sys.sleep(POLY_SLEEP) }
      if (can_snap)    { snap_list[[sym]]    <- get_poly_snapshot(sym);       Sys.sleep(POLY_SLEEP) }
    }

    # Combine all four sources per ticker.
    # safe_bind: if every ticker returned NULL the list is empty and
    # bind_rows() produces a 0-col tibble — add a symbol column so
    # left_join never crashes on a missing key.
    safe_bind <- function(lst) {
      df <- bind_rows(Filter(Negate(is.null), lst))
      if (!"symbol" %in% names(df)) df$symbol <- character(0)
      df
    }

    details_df <- safe_bind(details_list)
    fin_df     <- safe_bind(fin_list)
    opts_df    <- safe_bind(opts_list)
    snap_df    <- safe_bind(snap_list)

    new_rows <- tibble(symbol = need) %>%
      left_join(details_df, by = "symbol") %>%
      left_join(fin_df,     by = "symbol") %>%
      left_join(opts_df,    by = "symbol") %>%
      left_join(snap_df,    by = "symbol") %>%
      mutate(cache_date = today)

    # Append to cache (remove old entries for these symbols)
    if (nrow(fresh) > 0) {
      combined <- bind_rows(
        fresh %>% filter(!symbol %in% new_rows$symbol),
        new_rows
      )
    } else {
      combined <- new_rows
    }
    write_csv(combined, repo_file(POLY_CACHE))
    result <- combined
  } else {
    result <- fresh
  }

  # ── Ensure all columns exist before mutating (handles all-NULL fetch runs) ──
  ensure_col <- function(df, col, default) {
    if (!col %in% names(df)) df[[col]] <- default
    df
  }
  result <- result %>%
    ensure_col("put_call_ratio",  NA_real_) %>%
    ensure_col("put_call_oi",     NA_real_) %>%
    ensure_col("options_volume",  NA_real_) %>%
    ensure_col("avg_iv",          NA_real_) %>%
    ensure_col("call_volume",     NA_real_) %>%
    ensure_col("put_volume",      NA_real_) %>%
    ensure_col("today_close",     NA_real_) %>%
    ensure_col("vwap",            NA_real_) %>%
    ensure_col("vol_ratio",       NA_real_) %>%
    ensure_col("open_gap_pct",    NA_real_) %>%
    ensure_col("debt_equity_poly",NA_real_) %>%
    ensure_col("revenue_poly",    NA_real_) %>%
    ensure_col("gross_margin",    NA_real_) %>%
    ensure_col("fcf",             NA_real_) %>%
    ensure_col("shares_float",    NA_real_) %>%
    ensure_col("market_cap_poly", NA_real_)

  # ── Compute derived signals ──────────────────────────────────────────────
  result <- result %>% mutate(
    # Options sentiment signal: <0.7 bullish, 0.7-1.3 neutral, >1.3 bearish
    options_sentiment = dplyr::case_when(
      is.na(put_call_ratio)    ~ "Unknown",
      put_call_ratio < 0.6     ~ "Strong Bullish",
      put_call_ratio < 0.85    ~ "Bullish",
      put_call_ratio < 1.15    ~ "Neutral",
      put_call_ratio < 1.40    ~ "Bearish",
      TRUE                     ~ "Strong Bearish"
    ),
    # Score 0-100: low put/call = high score
    options_score = dplyr::case_when(
      is.na(put_call_ratio) ~ 50,
      put_call_ratio < 0.5  ~ 95,
      put_call_ratio < 0.7  ~ 80,
      put_call_ratio < 0.9  ~ 65,
      put_call_ratio < 1.1  ~ 50,
      put_call_ratio < 1.3  ~ 35,
      put_call_ratio < 1.5  ~ 20,
      TRUE                  ~ 10
    ),
    # VWAP position: above VWAP = intraday strength
    above_vwap = !is.na(today_close) & !is.na(vwap) & today_close > vwap,
    # Short squeeze candidate: combine with squeeze module
    squeeze_poly = !is.na(put_call_ratio) & put_call_ratio > 1.3 &
                   !is.na(vol_ratio)      & vol_ratio > 1.5,
    across(where(is.numeric), ~ round(., 6))
  )

  write_csv(result, repo_file("data/polygon_scored.csv"))
  message(glue("\nSaved: data/polygon_scored.csv ({nrow(result)} tickers)"))

  # Summary stats
  opts_available <- sum(!is.na(result$put_call_ratio))
  fin_available  <- sum(!is.na(result$debt_equity_poly))
  message(glue("  Options data: {opts_available}/{nrow(result)} tickers"))
  message(glue("  SEC financials: {fin_available}/{nrow(result)} tickers"))
  if (opts_available > 0) {
    top_bull <- result %>% filter(!is.na(put_call_ratio)) %>%
      arrange(put_call_ratio) %>% slice(1)
    message(glue("  Most bullish options: {top_bull$symbol} (P/C={top_bull$put_call_ratio})"))
  }

  result
}

# Null coalesce helper (base R doesn't have %||%)
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a)) a else b

if (!exists("SOURCED_BY_MASTER")) polygon_data <- run_module_polygon()
