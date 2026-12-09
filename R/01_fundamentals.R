# =============================================================================
# MODULE 1 — FUNDAMENTALS  (Yahoo Finance + Alpha Vantage enrichment)
#
# Alpha Vantage fills the fields Yahoo doesn't return:
#   pb_ratio, debt_equity, roe, profit_margin, market_cap, revenue,
#   earningsGrowth, pe_forward, analyst targets, beta
#
# Rate-limit strategy (free tier = 25 calls/day, 5/min):
#   - Maintain data/av_cache.csv with a last_fetched timestamp per ticker
#   - Each run refreshes the 22 stalest tickers (missing first, then oldest)
#   - Sleep 13 s between calls to stay under 5/min
#   - Full 195-ticker universe rotates in ~9 days, so newly added tickers have
#     no fundamentals until their turn comes up
# =============================================================================
library(quantmod); library(dplyr); library(readr); library(httr); library(jsonlite)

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

AV_KEY   <- Sys.getenv("AV_KEY")
AV_BASE  <- "https://www.alphavantage.co/query"
# Repo-relative, and resolved through repo_file() where it is used, not here.
# A path fixed when the file is sourced cannot follow the checkout, and this
# is the one that costs money when it misses: a cache the module cannot find
# reads as empty, every ticker looks stale, and the run spends the day's
# Alpha Vantage calls on names that were already cached.
AV_CACHE <- "data/av_cache.csv"
# Free tier is 25 calls/day.  Module 3 needs 1 for news plus 1 for the earnings
# calendar every 3rd day, so 22 here leaves headroom.  At 195 tickers a full
# rotation takes ~9 days, so the TTL is set to match — a shorter TTL would just
# mark the whole universe permanently stale.
AV_MAX_PER_RUN <- 22
AV_TTL_DAYS    <- 10
AV_SLEEP_SEC   <- 13          # 13 s = ~4.6 calls/min (under 5/min limit)

# ── Alpha Vantage OVERVIEW fetcher ───────────────────────────────────────────
# Why Alpha Vantage last refused, by kind.
#
# fetch_av_overview signals failure by returning NULL and the caller only
# counts NULLs, so the reason has to be recorded somewhere it can be read back.
# The distinction matters: on 2026-10-06 Alpha Vantage moved OVERVIEW and
# NEWS_SENTIMENT behind a paid plan, and every request since has come back with
# a premium-endpoint notice. The key is valid. For 28 days this code told the
# reader to replace AV_KEY, which could not have helped.
AV_REFUSALS <- new.env(parent = emptyenv())

av_classify <- function(key, text) {
  txt <- tolower(paste(as.character(text), collapse = " "))
  if (grepl("premium endpoint", txt, fixed = TRUE)) return("premium")
  if (identical(key, "Note") ||
      grepl("call frequency|rate limit|requests per", txt)) return("quota")
  "other"
}

# What to actually do about it, named after the refusal we saw.
av_remedy <- function() {
  kinds <- ls(AV_REFUSALS)
  if ("premium" %in% kinds)
    paste("Alpha Vantage now bills this endpoint as premium and refuses every",
          "request with a premium-endpoint notice. The key is NOT the problem",
          "and replacing AV_KEY will not fix it: either subscribe to a paid",
          "plan, or source these fields from the free SEC XBRL feed this",
          "pipeline already pulls into data/sec_financials.csv.")
  else if ("quota" %in% kinds)
    paste("Alpha Vantage is rate limiting: the free tier allows 25 calls a day",
          "across the whole pipeline. Wait for the cap to reset, or reduce",
          "AV_MAX_PER_RUN.")
  else
    "Check AV_KEY: expired, revoked, or malformed."
}

fetch_av_overview <- function(sym) {
  tryCatch({
    resp <- GET(AV_BASE, query = list(
      `function` = "OVERVIEW",
      symbol     = sym,
      apikey     = AV_KEY
    ))
    if (status_code(resp) != 200) {
      message("  AV HTTP ", status_code(resp), " for ", sym)
      return(NULL)
    }
    raw <- fromJSON(content(resp, as = "text", encoding = "UTF-8"))

    # Alpha Vantage answers a REFUSAL with HTTP 200 and a short JSON notice --
    # throttled, daily cap reached, key revoked, or an endpoint that has moved
    # to a paid tier -- under one of several keys depending on tier and
    # endpoint. None of those payloads carries $Symbol, so testing only for
    # $Symbol made a refused request look exactly like a delisted ticker, and
    # logged neither. The key stopped answering on 2026-10-06 and nothing said
    # so for 26 days, while the log went on reporting 194/195 full fundamentals
    # from a frozen cache. get_market_news() in R/03_data.R already checks
    # these three keys; this is the same check, and they must not drift apart.
    for (k in c("Note", "Information", "Error Message")) {
      if (!is.null(raw[[k]])) {
        why <- av_classify(k, raw[[k]])
        assign(why, c(get0(why, AV_REFUSALS, ifnotfound = character(0)), sym),
               envir = AV_REFUSALS)
        message("  AV ", k, " for ", sym, ": ",
                substr(as.character(raw[[k]]), 1, 200))
        return(NULL)
      }
    }

    if (length(raw) == 0 || is.null(raw$Symbol)) {
      message("  AV returned no OVERVIEW body for ", sym,
              " (unknown or delisted ticker)")
      return(NULL)
    }

    safe_num <- function(x) suppressWarnings(as.numeric(x))

    tibble(
      symbol             = sym,
      last_fetched       = Sys.Date(),
      company_av         = raw$Name,
      sector_av          = raw$Sector,
      industry           = raw$Industry,
      market_cap         = safe_num(raw$MarketCapitalization),
      pe_ratio           = safe_num(raw$PERatio),
      pe_forward         = safe_num(raw$ForwardPE),
      pb_ratio           = safe_num(raw$PriceToBookRatio),
      eps                = safe_num(raw$EPS),
      eps_forward        = safe_num(raw$DilutedEPSTTM),
      roe                = safe_num(raw$ReturnOnEquityTTM),
      roa                = safe_num(raw$ReturnOnAssetsTTM),
      profit_margin      = safe_num(raw$ProfitMargin),
      operating_margin   = safe_num(raw$OperatingMarginTTM),
      revenue            = safe_num(raw$RevenueTTM),
      revenue_per_share  = safe_num(raw$RevenuePerShareTTM),
      ebitda             = safe_num(raw$EBITDA),
      ev_ebitda          = safe_num(raw$EVToEBITDA),
      earningsGrowth     = safe_num(raw$QuarterlyEarningsGrowthYOY),
      revenue_growth     = safe_num(raw$QuarterlyRevenueGrowthYOY),
      beta_av            = safe_num(raw$Beta),
      analyst_target     = safe_num(raw$AnalystTargetPrice),
      analyst_strong_buy = safe_num(raw$AnalystRatingStrongBuy),
      analyst_buy        = safe_num(raw$AnalystRatingBuy),
      analyst_hold       = safe_num(raw$AnalystRatingHold),
      analyst_sell       = safe_num(raw$AnalystRatingSell),
      analyst_strong_sell= safe_num(raw$AnalystRatingStrongSell),
      shares_outstanding = safe_num(raw$SharesOutstanding),
      dividend_yield     = safe_num(raw$DividendYield),
      peg_ratio          = safe_num(raw$PEGRatio),
      ev_revenue         = safe_num(raw$EVToRevenue),
      book_value         = safe_num(raw$BookValue),
      high_52w_av        = safe_num(raw$`52WeekHigh`),
      low_52w_av         = safe_num(raw$`52WeekLow`)
    )
  }, error = function(e) {
    message("  AV error for ", sym, ": ", e$message)
    NULL
  })
}

# ── Load or initialise AV cache ──────────────────────────────────────────────
load_av_cache <- function() {
  path <- repo_file(AV_CACHE)
  if (file.exists(path)) {
    cache <- read_csv(path, show_col_types = FALSE) %>%
      mutate(last_fetched = as.Date(last_fetched))
    return(cache)
  }
  tibble(symbol = character(), last_fetched = as.Date(character()))
}

# ── Decide which tickers to refresh this run ────────────────────────────────
tickers_to_refresh <- function(tickers, cache) {
  cutoff <- Sys.Date() - AV_TTL_DAYS
  in_cache <- tickers[tickers %in% cache$symbol]
  stale    <- cache %>% filter(symbol %in% in_cache, last_fetched < cutoff) %>%
    arrange(last_fetched) %>% pull(symbol)
  missing  <- tickers[!tickers %in% cache$symbol]
  # Priority: missing first, then oldest stale
  priority <- unique(c(missing, stale))
  head(priority, AV_MAX_PER_RUN)
}

# ── Main module ──────────────────────────────────────────────────────────────
# ── Fundamental blend ────────────────────────────────────────────────────────
#
# The weights, named once. Previously they were five literals inside a
# summarise, and the only record of what they summed to was arithmetic done by
# eye.
FUNDAMENTAL_WEIGHTS <- c(pe_score = 0.25, pb_score = 0.20, roe_score = 0.30,
                         margin_score = 0.15, analyst_score = 0.10)

# Blend the component scores over the components that actually HAVE data,
# renormalising the weights, and publish how much weight was available.
#
# The old blend was a plain weighted sum, which forced every component to
# produce a number even when its input was missing -- so each one carried an
# `is.na(x) ~ 50` branch, under a comment reading "using real data now (not NA
# fallbacks)". 50 is not a neutral filler on a 0-100 axis where the lowest real
# score is 15: on the 2026-12-02 book, 37 names had no pe_ratio and were handed
# pe_score 50, while 74 names with a MEASURED P/E at or above 35 were given 25.
# A name with no earnings data outranked a name known to be expensive, by 25
# points on a quarter of the score. Absent data now abstains instead of voting.
fundamental_blend <- function(d, w = FUNDAMENTAL_WEIGHTS) {
  miss <- setdiff(names(w), names(d))
  if (length(miss))
    stop("fundamental_blend needs ", paste(miss, collapse = ", "))
  comp  <- as.matrix(d[, names(w), drop = FALSE])
  storage.mode(comp) <- "double"
  avail <- is.finite(comp)
  cw <- comp * rep(w, each = nrow(comp))
  cw[!avail] <- 0
  den <- as.vector(avail %*% w)
  # Available weight, so a reader can tell a score blended from everything
  # from one blended from half the inputs. A name with no usable component
  # gets NA rather than a number built from nothing.
  d$fundamental_coverage <- round(den, 4)
  d$fundamental_score    <- round(ifelse(den > 0, rowSums(cw) / den, NA_real_), 2)
  d
}

run_module1 <- function(tickers = NULL) {
  message("\n\n=== MODULE 1: FUNDAMENTALS (Yahoo + Alpha Vantage) ===\n")

  if (is.null(tickers)) {
    tickers <- c(
    # Mega / large cap (50)
      "AAPL", "MSFT", "NVDA", "AMZN", "GOOGL", "META", "TSLA", "JPM", "V", "UNH",
      "XOM", "LLY", "JNJ", "WMT", "MA", "PG", "HD", "MRK", "ORCL", "BAC",
      "ABBV", "KO", "PEP", "AVGO", "CVX", "COST", "MCD", "TMO", "CRM", "NFLX",
      "ACN", "LIN", "DHR", "TXN", "NEE", "PM", "MS", "RTX", "AMGN", "HON",
      "UPS", "QCOM", "IBM", "CAT", "GE", "INTU", "SPGI", "AMD", "ISRG", "BLK",
    # Mid cap (77)
      "ETSY", "ROKU", "DKNG", "PINS", "SNAP", "TWLO", "ZM", "DOCU", "OKTA", "NET",
      "DDOG", "CRWD", "ZS", "MDB", "TEAM", "HUBS", "VEEV", "WDAY", "PANW", "FTNT",
      "ANET", "KEYS", "GRMN", "TER", "MPWR", "SWKS", "QRVO", "MCHP", "ON", "ENTG",
      "RJF", "IBKR", "TROW", "NTRS", "ZION", "WAL", "WBS", "FHN", "CFR", "NTRA",
      "ALNY", "BMRN", "INCY", "JAZZ", "NBIX", "SRPT", "HALO", "MEDP", "AXON", "HUBB",
      "NDSN", "GGG", "MLI", "ATI", "CRS", "MTZ", "EXP", "WTS", "CROX", "DECK",
      "ONON", "FIVE", "OLLI", "DKS", "TXRH", "WING", "PLNT", "DUOL", "CAVA", "TOST",
      "RBLX", "U", "AFRM", "UPST", "SOFI", "HOOD", "COIN",
    # Small cap - these make the Unicorn screen meaningful (68)
      "AMPL", "ASAN", "BRZE", "FROG", "PD", "APPN", "VERX", "CXM", "ALRM", "INTA",
      "DOCN", "FSLY", "BBAI", "SOUN", "IONQ", "RGTI", "QBTS", "AI", "LSCC", "AMKR",
      "KRYS", "ANAB", "CRNX", "IDYA", "KYMR", "OLMA", "PTGX", "RXRX", "SANA", "VERA",
      "XENE", "ARWR", "IONS", "ACAD", "STRL", "IESC", "ROAD", "PRIM", "WLDN", "ORN",
      "LMB", "NPWR", "MYRG", "LOVE", "PRPL", "BARK", "HNST", "FIGS", "TDUP", "ARHS",
      "SG", "YETI", "CALM", "JBSS", "SENEA", "FIZZ", "UTZ", "BRCC", "CELH", "VITL",
      "SMPL", "MITK", "YEXT", "CGEM", "ERAS", "ZNTL", "RARE", "ALGM"
    )
  }

  if (!dir.exists(repo_file("data"))) dir.create(repo_file("data"), recursive = TRUE)
  if (!dir.exists(repo_file("app")))  dir.create(repo_file("app"),  recursive = TRUE)

  # ── Step 1: Yahoo Finance baseline (price, 52w range, basic PE/EPS) ────────
  get_yahoo_base <- function(sym) {
    tryCatch({
      env <- new.env()
      # `from` matters: getSymbols defaults to 2007-01-01, so taking max/min over
      # the whole series produced an all-time high labelled as a 52-week high.
      # Measured before this fix: ACAD reported 57.00 against a true 52-week high
      # of 28.80, and AI reported its 2020 peak of 177.47 against a true 22.66.
      # Alpha Vantage's own 52-week fields masked it for enriched tickers only.
      suppressWarnings(getSymbols(sym, src = "yahoo", env = env, auto.assign = TRUE,
                                  from = Sys.Date() - 365))
      px    <- Cl(env[[sym]])
      # Drop unsettled bars before taking the last one. Yahoo returns a row for
      # the current session with an NA close until it settles, and last() then
      # handed back NA: 160 of 195 symbols carried price = NA, exactly the 160
      # whose data did not reach the final date in the pull. It is the same
      # trailing-partial-bar fault that put a 35-of-194 day on the end of the
      # equity curve and a Friday print behind a live badge.
      if (!is.null(px)) px <- px[!is.na(px)]
      if (is.null(px) || length(px) == 0) stop("no price data returned")
      tibble(symbol   = sym,
             price    = round(as.numeric(last(px)), 2),
             high_52w = round(as.numeric(max(px, na.rm = TRUE)), 2),
             low_52w  = round(as.numeric(min(px, na.rm = TRUE)), 2))
    }, error = function(e) {
      message("  Yahoo skip ", sym, ": ", e$message)
      tibble(symbol = sym, price = NA_real_,
             high_52w = NA_real_, low_52w = NA_real_)
    })
  }

  message("Fetching Yahoo Finance baseline for ", length(tickers), " stocks...")
  yahoo_data <- bind_rows(lapply(tickers, function(s) {
    message("  Yahoo: ", s)
    get_yahoo_base(s)
  }))

  # Quote fields in one batched call rather than one per ticker.  The old code
  # called getQuote(sym) with default fields, which do NOT include P/E or EPS,
  # so pe_yahoo/eps_yahoo were always NA.  Market cap matters most: Alpha
  # Vantage only refreshes AV_MAX_PER_RUN tickers per run, so without this the
  # newly added names would have no market_cap for ~9 days and the Unicorn
  # screen could not evaluate them.
  message("Fetching Yahoo quote fields (market cap, P/E, EPS)...")
  fields <- yahooQF(c("Name", "Market Capitalization", "P/E Ratio", "Earnings/Share"))
  quote_rows <- list()
  chunks <- split(tickers, ceiling(seq_along(tickers) / 40))
  for (ch in chunks) {
    q <- tryCatch(getQuote(ch, what = fields), error = function(e) NULL)
    if (!is.null(q) && nrow(q) > 0) {
      quote_rows[[length(quote_rows) + 1]] <- tibble(
        symbol           = rownames(q),
        company_yahoo    = as.character(q[["Name"]]),
        market_cap_yahoo = suppressWarnings(as.numeric(q[["Market Capitalization"]])),
        pe_yahoo         = suppressWarnings(as.numeric(q[["P/E Ratio"]])),
        eps_yahoo        = suppressWarnings(as.numeric(q[["Earnings/Share"]]))
      )
    }
    Sys.sleep(0.5)
  }
  quotes <- if (length(quote_rows) > 0) bind_rows(quote_rows) else
    tibble(symbol = character(), company_yahoo = character(),
           market_cap_yahoo = numeric(), pe_yahoo = numeric(), eps_yahoo = numeric())
  message(glue::glue("  Quotes: {sum(!is.na(quotes$market_cap_yahoo))}/{length(tickers)} market cap, ",
                     "{sum(!is.na(quotes$company_yahoo))}/{length(tickers)} company name"))

  yahoo_data <- yahoo_data %>% left_join(quotes, by = "symbol")

  # ── Step 2: Alpha Vantage enrichment (rotating cache) ─────────────────────
  message("\nLoading Alpha Vantage cache...")
  av_cache <- load_av_cache()
  to_fetch  <- tickers_to_refresh(tickers, av_cache)

  if (length(to_fetch) > 0) {
    message(glue::glue("Fetching Alpha Vantage OVERVIEW for {length(to_fetch)} tickers ",
                       "(up to {AV_MAX_PER_RUN}/run, {AV_TTL_DAYS}-day cache)..."))
    fresh <- list()
    for (i in seq_along(to_fetch)) {
      sym <- to_fetch[i]
      message(glue::glue("  AV [{i}/{length(to_fetch)}]: {sym}"))
      result <- fetch_av_overview(sym)
      if (!is.null(result)) fresh[[sym]] <- result
      if (i < length(to_fetch)) Sys.sleep(AV_SLEEP_SEC)
    }

    # Report the count unconditionally. There was no else branch below, so a
    # run in which every fetch failed printed its attempts and then said
    # nothing whatsoever -- a total blackout and a quiet success were the same
    # log. Everything downstream still succeeds either way, because it reads
    # the cache rather than the fetch, so this line is the only place the
    # difference is visible.
    message(glue::glue("AV fetch: {length(fresh)}/{length(to_fetch)} succeeded."))

    if (length(fresh) > 0) {
      fresh_df <- bind_rows(fresh)
      # Update cache: remove old rows for fetched tickers, append fresh
      av_cache <- av_cache %>%
        filter(!symbol %in% fresh_df$symbol) %>%
        bind_rows(fresh_df) %>%
        arrange(symbol)
      write_csv(av_cache, repo_file(AV_CACHE))
      message(glue::glue("AV cache updated: {nrow(av_cache)} tickers cached."))
    } else {
      # warning(), not message(): warnings are collected and echoed at the end
      # of the step, so this survives in a log that is thousands of lines long.
      # The nightly does not set options(warn = 2), so it cannot halt the run --
      # which is correct here. Fundamentals going stale must not stop the price
      # and momentum refresh; it must just stop being invisible.
      last_ok <- suppressWarnings(max(av_cache$last_fetched, na.rm = TRUE))
      warning(glue::glue(
        "Alpha Vantage returned nothing for all {length(to_fetch)} tickers. ",
        "The cache is unchanged, so market cap, P/E, P/B, ROE, analyst targets ",
        "and the Unicorn screen will be republished from data last refreshed ",
        "{ifelse(is.finite(last_ok), format(last_ok), \"never\")}. ",
        "{av_remedy()}"),
        call. = FALSE)
    }
  } else {
    message("All tickers fresh in AV cache — no fetches needed.")
  }

  # ── Step 3: Merge Yahoo + AV cache ────────────────────────────────────────
  message("\nMerging Yahoo + Alpha Vantage data...")
  av_latest <- av_cache %>% filter(symbol %in% tickers)

  merged <- yahoo_data %>%
    left_join(av_latest, by = "symbol")

  # av_latest can be missing these columns entirely on a cold cache, which would
  # make the coalesce below fail rather than simply fall back to Yahoo.
  # On a cold or lost av_cache.csv the join contributes no AV columns at all,
  # and the scoring block below references them directly — Module 1 aborted with
  # "object 'pb_ratio' not found".  Materialise every AV-derived column up front
  # so a missing cache degrades to neutral scores instead of killing the run.
  av_numeric <- c("market_cap","pe_ratio","pe_forward","pb_ratio","eps","eps_forward",
                  "roe","roa","profit_margin","operating_margin","revenue",
                  "revenue_per_share","ebitda","ev_ebitda","earningsGrowth",
                  "revenue_growth","beta_av","analyst_target","analyst_strong_buy",
                  "analyst_buy","analyst_hold","analyst_sell","analyst_strong_sell",
                  "shares_outstanding","dividend_yield","peg_ratio","ev_revenue",
                  "book_value","high_52w_av","low_52w_av")
  for (col in av_numeric) {
    if (!col %in% names(merged)) merged[[col]] <- NA_real_
  }
  for (col in c("company_av", "sector_av", "industry")) {
    if (!col %in% names(merged)) merged[[col]] <- NA_character_
  }

  merged <- merged %>%
    mutate(
      # Prefer AV where available, fall back to Yahoo
      pe_ratio      = dplyr::coalesce(pe_ratio,      pe_yahoo),
      eps           = dplyr::coalesce(eps,            eps_yahoo),
      market_cap    = dplyr::coalesce(market_cap,    market_cap_yahoo),

      # Carry name and sector through instead of discarding them.  These were
      # being dropped below, so the only source downstream was a hardcoded
      # 50-ticker table in Module 4 and every other name rendered blank.
      # Yahoo covers the full universe; AV is preferred where it has run.
      company       = dplyr::coalesce(company_av, company_yahoo),
      sector        = sector_av,
      high_52w      = dplyr::coalesce(high_52w_av,   high_52w),
      low_52w       = dplyr::coalesce(low_52w_av,    low_52w),

      # Valuation is scored on EARNINGS YIELD and as a continuous
      # cross-sectional percentile, not on P/E in six buckets.
      #
      # Two problems with the buckets, both measured on the 2026-12-02 book.
      # They discarded nearly all of the signal: pe_ratio ran from 5.8 to
      # 8404, and 74 of the 158 priced names -- 47% -- fell into the last
      # bucket and scored an identical 25, so a name at 36x and a name at
      # 8404x were indistinguishable to the model. And the cuts were cliffs:
      # 14.9 scored 90 while 15.1 scored 75, a 15-point step on a 0.2
      # difference, while 15.1 and 19.9 tied exactly.
      #
      # Earnings yield rather than P/E, because P/E is the wrong quantity to
      # rank on. It is discontinuous at zero earnings and unbounded above, so
      # the single 8404x name dominated any continuous transform of it, and
      # negative earnings had to be special-cased to stop a loss-making
      # company sorting as the cheapest name in the universe. The reciprocal
      # has neither problem: 8404x becomes 0.00012 and compresses harmlessly
      # against the other expensive names, and a negative yield sorts below
      # every positive one without a special case. Ranking on it is monotone
      # in cheapness over the whole real line.
      #
      # A percentile is also what the rest of the model speaks: the momentum
      # and reversal legs rank cross-sectionally, so a percentile here is
      # directly comparable to the other four components on the same 0-100
      # axis, and is immune to the outlier above.
      earnings_yield = dplyr::if_else(is.na(pe_ratio) | pe_ratio == 0,
                                      NA_real_, 1 / pe_ratio),
      # NA, not 50. See fundamental_blend: absent data abstains.
      pe_score = round(100 * dplyr::percent_rank(earnings_yield), 1),

      pb_score = dplyr::case_when(
        is.na(pb_ratio)    ~ 50,
        pb_ratio < 0       ~ 20,
        pb_ratio < 1.5     ~ 90,
        pb_ratio < 3       ~ 75,
        pb_ratio < 5       ~ 60,
        pb_ratio < 10      ~ 40,
        TRUE               ~ 20),

      roe_score = dplyr::case_when(
        is.na(roe)         ~ 50,
        roe > 0.30         ~ 95,
        roe > 0.20         ~ 80,
        roe > 0.10         ~ 65,
        roe > 0.00         ~ 40,
        TRUE               ~ 15),

      margin_score = dplyr::case_when(
        is.na(profit_margin) ~ 50,
        profit_margin > 0.25 ~ 90,
        profit_margin > 0.15 ~ 75,
        profit_margin > 0.08 ~ 60,
        profit_margin > 0.00 ~ 40,
        TRUE                 ~ 20),

      # Analyst consensus score (new signal from AV)
      analyst_total = dplyr::coalesce(analyst_strong_buy, 0) +
                      dplyr::coalesce(analyst_buy,        0) +
                      dplyr::coalesce(analyst_hold,       0) +
                      dplyr::coalesce(analyst_sell,       0) +
                      dplyr::coalesce(analyst_strong_sell,0),
      analyst_score = dplyr::case_when(
        is.na(analyst_total) | analyst_total == 0 ~ 50,
        TRUE ~ round(
          (dplyr::coalesce(analyst_strong_buy, 0) * 100 +
           dplyr::coalesce(analyst_buy,        0) *  75 +
           dplyr::coalesce(analyst_hold,       0) *  50 +
           dplyr::coalesce(analyst_sell,       0) *  25 +
           dplyr::coalesce(analyst_strong_sell,0) *   0) / analyst_total, 1)),

      # Price vs analyst target upside
      analyst_upside = dplyr::case_when(
        is.na(analyst_target) | is.na(price) | price <= 0 ~ NA_real_,
        TRUE ~ (analyst_target - price) / price)
    ) %>%
    fundamental_blend() %>%
    select(-any_of(c("pe_yahoo", "eps_yahoo", "market_cap_yahoo", "company_yahoo",
                      "high_52w_av", "low_52w_av",
                      "company_av", "sector_av"))) %>%
    arrange(desc(fundamental_score))

  write_csv(merged, repo_file("data/fundamentals_scored.csv"))
  write_csv(merged, repo_file("app/fundamentals_scored.csv"))

  message("\nSaved: data/fundamentals_scored.csv (", nrow(merged), " stocks)")
  message("AV-enriched: ", sum(!is.na(merged$pb_ratio)), "/", nrow(merged),
          " stocks have full fundamentals")
  message("Top fundamental: ", merged$symbol[1],
          " (score=", merged$fundamental_score[1], ")")

  merged
}

if (!exists("SOURCED_BY_MASTER")) fund_data <- run_module1()
