# Every pipeline path is relative to the REPOSITORY ROOT, and modules 01-04
# used to resolve every one of them against the WORKING DIRECTORY instead.
# Nothing failed when the two differed:
#
#   - a run from R/ created R/data/ and R/app/ and filled them. That tree was
#     committed and stayed for six months, and the run read whatever stale
#     book R/data/ held and computed on it.
#   - a run from app/, Shiny's working directory, writes into the real
#     app/data/. test-repo-hygiene.R allow-lists that directory, so not even
#     the committed-evidence guard can see it.
#   - a cache that resolves to the wrong place reads as an EMPTY cache. For
#     data/av_cache.csv that makes every ticker look stale, and the run spends
#     the day's Alpha Vantage calls re-fetching names that were already cached.
#
# repo_file() in R/00_utils.R now anchors every path to the checkout. These
# tests EXECUTE the modules rather than read them. The whole chain, 01 through
# 04 with every fetcher stubbed, runs in a scratch checkout from its root, from
# R/ and from app/, and has to write exactly the same files to exactly the
# same place every time. Run from outside any checkout, every module has to
# refuse before it fetches anything or creates anything. The run from the root
# is the positive control: it proves the fixture writes at all, so "nothing
# landed in the wrong place" is not a pass for a fixture that never wrote.
#
# Nothing here touches the live book. Each run first checks that the scratch
# checkout is what resolves, and refuses to start otherwise. The last block
# then asserts that data/ and app/ are byte-identical to how this file found
# them.

pkgs_ok  <- have_pkgs("dplyr", "readr", "tibble", "tidyr", "glue", "httr", "jsonlite") &&
            have_pkgs("lubridate", "quantmod", "xts", "zoo", "TTR", "tidyquant")
pkgs_why <- missing_pkgs("dplyr", "readr", "tibble", "tidyr", "glue", "httr",
                         "jsonlite", "lubridate", "quantmod", "xts", "zoo", "TTR",
                         "tidyquant")

# The live book, fingerprinted before anything below runs.
book_md5 <- function() {
  f <- list.files(c(repo_path("data"), repo_path("app")), recursive = TRUE,
                  all.files = TRUE, full.names = TRUE)
  tools::md5sum(sort(f))
}
book_before <- book_md5()

# Every file AND directory under d, relative to it. Directories count: a
# dir.create() at the wrong place leaves an empty stray tree even when no
# write follows it.
tree <- function(d) sort(list.files(d, recursive = TRUE, all.files = TRUE,
                                    include.dirs = TRUE, no.. = TRUE))

real_root <- normalizePath(repo_root, winslash = "/")

if (pkgs_ok) {
  suppressPackageStartupMessages({ library(dplyr); library(readr); library(tibble) })
  SOURCED_BY_MASTER <- TRUE
  source(repo_path("R", "00_utils.R"), local = TRUE)

  # The modules, loaded once into one environment so the stubs below can
  # replace their fetchers. Each module's own bootstrap stanza is skipped here,
  # because repo_file() is already visible; the subprocess block further down
  # is what exercises it.
  mods <- new.env(parent = environment())
  for (m in c("01_fundamentals.R", "02_momentum.R", "02b_polygon.R",
              "03_data.R", "04_master_score.R"))
    suppressMessages(suppressPackageStartupMessages(
      source(repo_path("R", m), local = mods)))

  TICKERS     <- c("AAA", "BBB", "CCC", "DDD", "EEE", "FFF")
  STALE_AV    <- "FFF"    # the one name the seeded Alpha Vantage cache lacks fresh
  UNCACHED_PG <- "EEE"    # the one name the seeded Polygon cache lacks
  AV_SENTINEL <- 123.45   # analyst_target the stub hands back for STALE_AV
  MCAP <- c(5e11, 2e11, 8e10, 4e9, 1.5e9, 9e8)

  # What each stub was asked for. Reset before every run.
  calls <- new.env()
  log_call <- function(what) calls$log <- c(calls$log, what)

  # ── Stubs ────────────────────────────────────────────────────────────────
  # The primitives every fetcher goes through. A path that reaches one of
  # these escaped its stub: it is recorded, so the test fails on it, and it
  # errors, so nothing goes out.
  for (fn in c("GET", "POST"))
    assign(fn, local({
      f <- fn
      function(...) {
        log_call(paste0("NETWORK:", f))
        stop("network call attempted in a test: ", f, call. = FALSE)
      }
    }), envir = mods)
  mods$Sys.sleep <- function(time) invisible(NULL)

  # One Alpha Vantage OVERVIEW row, in the columns fetch_av_overview returns.
  av_row <- function(sym, fetched, analyst_target = 50 + match(sym, TICKERS)) {
    i <- match(sym, TICKERS)
    tibble(symbol = sym, last_fetched = fetched, company_av = paste(sym, "Inc"),
           sector_av = c("TECHNOLOGY", "ENERGY")[1 + i %% 2], industry = "TEST",
           market_cap = MCAP[i], pe_ratio = 10 + 5 * i, pe_forward = 9 + 5 * i,
           pb_ratio = 1 + i, eps = 2 + i / 10, eps_forward = 2 + i / 10,
           roe = 0.05 * i, roa = 0.02 * i, profit_margin = 0.04 * i,
           operating_margin = 0.05 * i, revenue = 1e9 * i,
           revenue_per_share = 10 * i, ebitda = 2e8 * i, ev_ebitda = 8 + i,
           earningsGrowth = c(0.2, -0.1, 0.3, 0.1, -0.2, 0.15)[i],
           revenue_growth = c(0.1, 0.05, -0.05, 0.2, 0.1, -0.1)[i],
           beta_av = 0.8 + i / 10, analyst_target = analyst_target,
           analyst_strong_buy = i, analyst_buy = 2, analyst_hold = 3,
           analyst_sell = 1, analyst_strong_sell = 0,
           shares_outstanding = 1e8 * i, dividend_yield = 0.01, peg_ratio = 1.5,
           ev_revenue = 3, book_value = 20, high_52w_av = 80 + i,
           low_52w_av = 40 + i)
  }

  # Module 1: Yahoo prices and quotes, and the Alpha Vantage fetch.
  mods$getSymbols <- function(Symbols, env, ...) {
    log_call(paste0("getSymbols:", Symbols))
    i  <- match(Symbols, TICKERS)
    d  <- Sys.Date() - (299:0)
    px <- 40 + i + seq_along(d) * 0.05 * i
    m  <- cbind(px, px * 1.01, px * 0.99, px, 1e6, px)
    colnames(m) <- paste0(Symbols, c(".Open", ".High", ".Low", ".Close",
                                     ".Volume", ".Adjusted"))
    assign(Symbols, xts::xts(m, order.by = d), envir = env)
    invisible(Symbols)
  }
  mods$getQuote <- function(Symbols, ...) {
    log_call("getQuote")
    i <- match(Symbols, TICKERS)
    data.frame(Name = paste(Symbols, "Corp"), `Market Capitalization` = MCAP[i],
               `P/E Ratio` = 10 + 5 * i, `Earnings/Share` = 2 + i / 10,
               row.names = Symbols, check.names = FALSE)
  }
  mods$fetch_av_overview <- function(sym) {
    log_call(paste0("fetch_av_overview:", sym))
    av_row(sym, Sys.Date(), analyst_target = AV_SENTINEL)
  }

  # Module 2: three hundred weekday bars per symbol, SPY included, all on one
  # calendar and ending before any session that could still be in progress.
  mods$tq_get <- function(x, ...) {
    log_call("tq_get")
    days <- seq(Sys.Date() - 423, Sys.Date() - 3, by = "day")
    days <- days[!format(days, "%u") %in% c("6", "7")]
    bind_rows(lapply(seq_along(x), function(k) {
      t <- seq_along(days)
      close <- 30 * k * exp(cumsum(0.0004 * k + 0.012 * sin(t / (3 + k))))
      tibble(symbol = x[k], date = days, open = close * 0.995,
             high = close * 1.01, low = close * 0.99, close = close,
             volume = 1e6 + 1e4 * (t %% 5), adjusted = close)
    }))
  }

  # Module 2b: a free-tier key, on which every endpoint answers nothing.
  mods$poly_get <- function(path, query = list()) { log_call("poly_get"); NULL }

  # Module 3. get_earnings_calendar, get_sector_performance and
  # get_tv_channels are left REAL: they are the ones that read the book or a
  # cache before deciding whether to fetch.
  mods$YT_KEY <- ""
  mods$resolve_live_video <- function(channel_id) {
    log_call("resolve_live_video"); list(id = NA_character_, live = FALSE)
  }
  mods$get_short_interest <- function(tickers, fundamentals = NULL) {
    log_call("get_short_interest")
    n <- length(tickers)
    tibble(symbol = tickers, shares_short = 1e6 * seq_len(n),
           shares_short_prior = 1e6 * rev(seq_len(n)),
           short_ratio = seq(1, 6, length.out = n), float_shares = NA_real_,
           short_percent_float = seq(0.02, 0.2, length.out = n),
           short_source = "finra", settlement_date = "2026-11-28",
           shares_outstanding = 1e8, short_pct_basis = "shares outstanding",
           short_trend = rep(c("Increasing", "Stable", "Decreasing"), length.out = n))
  }
  mods$get_macro_data <- function() {
    log_call("get_macro_data")
    s <- c(DGS10 = "10Y Treasury", DGS2 = "2Y Treasury", DGS3MO = "3M Treasury",
           CPIAUCSL = "CPI", UNRATE = "Unemployment", FEDFUNDS = "Fed Funds Rate",
           T10Y2Y = "Yield Curve Spread")
    bind_rows(lapply(names(s), function(k)
      tibble(date = Sys.Date() - 0:29, price = 2 + nchar(k) / 10,
             series = s[[k]], ticker = k, value = 2 + nchar(k) / 10)))
  }
  mods$get_market_news <- function(n = 50) {
    log_call("get_market_news")
    tibble(symbol = TICKERS[1:3], title = paste("News on", TICKERS[1:3]),
           url = "https://example.invalid/news", publishedDate = Sys.time(),
           sentiment_score = c(0.2, -0.1, 0.4), category = "Earnings")
  }
  mods$get_wsb_trending <- function(n = 50) {
    log_call("get_wsb_trending")
    tibble(ticker = TICKERS[2:4], name = "x", mentions = c(30, 20, 10),
           upvotes = 5, rank = 1:3, rank_24h_ago = c(3, 1, 2))
  }
  mods$get_stocktwits_trending <- function() {
    log_call("get_stocktwits_trending")
    tibble(symbol = TICKERS[3:5], title = "x", watchlist_count = c(1000, 500, 200),
           bullish = c(30, 10, 5), bearish = c(10, 10, 5), fetched_at = Sys.time())
  }
  mods$get_stock_news <- function(tickers, fundamentals = NULL) {
    log_call("get_stock_news")
    tibble(symbol = tickers[1], title = "Headline", published = Sys.time())
  }
  mods$get_sec_filings <- function(tickers) {
    log_call("get_sec_filings")
    tibble(symbol = tickers[1], form = "10-Q", filed = Sys.Date() - 3)
  }
  mods$get_earnings_sec <- function(tickers, fundamentals = NULL) {
    log_call("get_earnings_sec"); tibble()
  }
  mods$get_finnhub_estimates <- function(tickers, ...) {
    log_call("get_finnhub_estimates"); tibble()
  }
  mods$get_sec_financials <- function(tickers) {
    log_call("get_sec_financials")
    tibble(symbol = tickers, fcf_sec = 1e8, debt_equity_sec = 0.5,
           gross_margin_sec = 0.4, revenue_sec = 1e9, total_debt_sec = 5e8,
           cash_sec = 2e8, rev_cagr_sec = 0.1)
  }

  # ── Scratch checkouts ────────────────────────────────────────────────────
  # R/00_utils.R as the root marker, an empty app/, and in data/ the four
  # files the modules READ before they write. Each seed carries something a
  # module can only reproduce by finding it, which is what turns "read from
  # the root" into an assertion.
  make_checkout <- function() {
    root <- tempfile("anchor-root-")
    for (d in c("R", "data", "app")) dir.create(file.path(root, d), recursive = TRUE)
    file.copy(repo_path("R", "00_utils.R"), file.path(root, "R", "00_utils.R"))
    write_csv(bind_rows(lapply(TICKERS, function(s)
      av_row(s, if (s == STALE_AV) Sys.Date() - 30 else Sys.Date()))),
      file.path(root, "data", "av_cache.csv"))
    write_csv(tibble(symbol = setdiff(TICKERS, UNCACHED_PG), cache_date = Sys.Date(),
                     put_call_ratio = 0.5),
              file.path(root, "data", "polygon_cache.csv"))
    write_csv(tibble(symbol = TICKERS, date = Sys.Date() + 10 * seq_along(TICKERS),
                     epsEstimated = 1.5, fetched_on = Sys.Date()),
              file.path(root, "data", "earnings_calendar.csv"))
    write_csv(tibble(channel = "Test TV", channel_id = "UC_TEST",
                     video_id = "SEEDED_ID", is_live = TRUE,
                     resolved_at = "2026-12-01 00:00:00"),
              file.path(root, "data", "tv_channels.csv"))
    normalizePath(root, winslash = "/")
  }

  # Every proxy variable pointed at a closed local port, so a fetch that
  # escaped both the stubs and the tripwires fails fast instead of reaching a
  # live API.
  NO_NET <- c(http_proxy = "http://127.0.0.1:9", https_proxy = "http://127.0.0.1:9",
              HTTP_PROXY = "http://127.0.0.1:9", HTTPS_PROXY = "http://127.0.0.1:9",
              ALL_PROXY = "http://127.0.0.1:9", all_proxy = "http://127.0.0.1:9",
              no_proxy = "", NO_PROXY = "")
  offline <- function(expr) {
    was <- Sys.getenv(names(NO_NET), unset = NA, names = TRUE)
    on.exit({
      for (v in names(was))
        if (is.na(was[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(was[v]))
    }, add = TRUE)
    do.call(Sys.setenv, as.list(NO_NET))
    expr
  }

  # Run the whole chain the way the nightly does, from `cwd`, and report
  # every path it added under `root`, what it asked the stubs for, and any
  # warning it raised.
  run_chain <- function(root, cwd) {
    old <- setwd(cwd)
    on.exit(setwd(old), add = TRUE)
    # Refuse to start unless the scratch checkout is what resolves. A resolver
    # bug has to fail here, not write over the live book.
    got <- find_repo_root()
    if (!identical(got, root))
      stop("scratch checkout did not resolve from ", cwd, ": got ", got)
    calls$log <- character(0)
    before <- tree(root)
    warns <- character(0)
    offline(withCallingHandlers(
      suppressMessages({
        mods$run_module1(TICKERS)
        mods$run_module2()          # tickers NULL: reads the universe from disk
        mods$run_module_polygon()
        mods$run_module3()
        mods$run_module4()
      }),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }))
    list(new = setdiff(tree(root), before), calls = calls$log, warnings = warns)
  }

  # Everything one run of the chain adds to a scratch checkout, whatever the
  # working directory was.
  EXPECTED_NEW <- c(
    paste0("data/", c("fundamentals_scored", "alpha_history", "spy_history",
                      "momentum_scored",
                      "price_history", "polygon_scored", "squeeze_scored",
                      "macro_data", "market_news", "sector_performance",
                      "wsb_trending", "stocktwits_trending", "stock_news",
                      "sec_filings", "sec_financials", "sentiment_history",
                      "master_scored", "score_history", "top15_sweetspot",
                      "top15_unicorns"), ".csv"),
    "data/meta.rds", "app/fundamentals_scored.csv", "app/data", "app/data/meta.rds")

  # The book landed at the root, and was read from there.
  expect_book_at_root <- function(res, root, where) {
    strays  <- setdiff(res$new, EXPECTED_NEW)
    missing <- setdiff(EXPECTED_NEW, res$new)
    expect_identical(strays, character(0),
                     info = paste0("run from ", where, " created ",
                                   paste(strays, collapse = ", ")))
    expect_identical(missing, character(0),
                     info = paste0("run from ", where, " never wrote ",
                                   paste(missing, collapse = ", ")))
    expect_identical(grep("^NETWORK:", res$calls, value = TRUE), character(0),
                     info = paste("a fetch escaped its stub, run from", where))
    expect_identical(res$warnings, character(0), info = where)

    # The Alpha Vantage cache was FOUND. A cache that resolves to the wrong
    # place reads as empty, and then every name is fetched, not just the stale
    # one; that is the call budget gone.
    expect_identical(grep("^fetch_av_overview:", res$calls, value = TRUE),
                     paste0("fetch_av_overview:", STALE_AV), info = where)
    av <- read_csv(file.path(root, "data", "av_cache.csv"), show_col_types = FALSE)
    expect_setequal(av$symbol, TICKERS)
    expect_equal(av$analyst_target[av$symbol == STALE_AV], AV_SENTINEL, info = where)

    # The Polygon cache was found: the seeded names kept their cached value.
    pg <- read_csv(file.path(root, "data", "polygon_scored.csv"), show_col_types = FALSE)
    expect_setequal(pg$symbol, TICKERS)
    expect_true(all(pg$put_call_ratio[pg$symbol != UNCACHED_PG] == 0.5), info = where)

    # The earnings and TV caches were found and kept, not refetched.
    ec <- read_csv(file.path(root, "data", "earnings_calendar.csv"), show_col_types = FALSE)
    expect_setequal(ec$symbol, TICKERS)
    tv <- read_csv(file.path(root, "data", "tv_channels.csv"), show_col_types = FALSE)
    expect_identical(tv$video_id, "SEEDED_ID", info = where)

    # And the universe module 1 wrote is the one every later module scored.
    ms <- read_csv(file.path(root, "data", "master_scored.csv"), show_col_types = FALSE)
    expect_setequal(ms$symbol, TICKERS)
    meta <- readRDS(file.path(root, "app", "data", "meta.rds"))
    expect_equal(meta$n_stocks, length(TICKERS))
  }
}

# ── find_repo_root() itself ──────────────────────────────────────────────────

test_that("the root is found from every directory of the real checkout", {
  skip_if_not(pkgs_ok, pkgs_why)
  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  for (sub in c(".", "R", "app", "app/data", "data", "tests/testthat")) {
    setwd(file.path(real_root, sub))
    expect_identical(find_repo_root(), real_root, info = sub)
    # Lazily: repo_file() resolves when it is called, so it follows the cwd.
    expect_identical(repo_file("data", "master_scored.csv"),
                     file.path(real_root, "data", "master_scored.csv"), info = sub)
  }
  expect_true(file.exists(repo_file("data", "fundamentals_scored.csv")))
})

test_that("outside a checkout there is no root, and no fallback to the cwd", {
  skip_if_not(pkgs_ok, pkgs_why)
  out <- tempfile("anchor-none-")
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  expect_error(find_repo_root(out), "not inside an EdgeScreener checkout")

  old <- setwd(out)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  expect_error(repo_file("data", "x.csv"), "not inside an EdgeScreener checkout")

  # README.md is the marker the test helper uses, and it is not enough here: a
  # README in some unrelated directory must not make that directory a root.
  writeLines("# not this project", file.path(out, "README.md"))
  expect_error(find_repo_root(), "not inside an EdgeScreener checkout")

  # Positive control: the actual marker makes it one.
  dir.create(file.path(out, "R"))
  file.create(file.path(out, "R", "00_utils.R"))
  expect_identical(find_repo_root(), normalizePath(out, winslash = "/"))
})

test_that("the nearest checkout wins over an enclosing one", {
  skip_if_not(pkgs_ok, pkgs_why)
  # A git worktree lives inside the main checkout (.claude/worktrees/<name>),
  # and a run inside it must write the worktree's book, not its host's.
  outer <- tempfile("anchor-outer-")
  inner <- file.path(outer, "worktrees", "inner")
  for (d in c(outer, inner)) {
    dir.create(file.path(d, "R"), recursive = TRUE)
    file.create(file.path(d, "R", "00_utils.R"))
  }
  dir.create(file.path(inner, "app"))
  on.exit(unlink(outer, recursive = TRUE), add = TRUE)
  expect_identical(find_repo_root(file.path(inner, "app")),
                   normalizePath(inner, winslash = "/"))
  expect_identical(find_repo_root(file.path(outer, "worktrees")),
                   normalizePath(outer, winslash = "/"))
})

# ── The modules, executed ───────────────────────────────────────────────────

test_that("run from the root, the chain writes the whole book there (positive control)", {
  skip_if_not(pkgs_ok, pkgs_why)
  root <- make_checkout()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  res <- run_chain(root, root)
  # The control's whole job: the fixture really does write, so the runs below
  # that find nothing out of place are finding something.
  expect_gt(length(res$new), 20L)
  expect_book_at_root(res, root, "the root")
})

test_that("run from R/, the chain writes the same book to the root and nothing under R/", {
  skip_if_not(pkgs_ok, pkgs_why)
  root <- make_checkout()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  res <- run_chain(root, file.path(root, "R"))
  expect_book_at_root(res, root, "R/")
  expect_identical(tree(file.path(root, "R")), "00_utils.R")
})

test_that("run from app/, nothing lands in the allow-listed app/data/ but meta.rds", {
  skip_if_not(pkgs_ok, pkgs_why)
  root <- make_checkout()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  res <- run_chain(root, file.path(root, "app"))
  expect_book_at_root(res, root, "app/")
  # app/data/ is where the deploy keeps meta.rds, so test-repo-hygiene.R cannot
  # object to anything in it. Only anchoring keeps the CSVs out.
  expect_identical(tree(file.path(root, "app")),
                   sort(c("data", "data/meta.rds", "fundamentals_scored.csv")))
})

test_that("outside any checkout, every module refuses before it fetches or writes", {
  skip_if_not(pkgs_ok, pkgs_why)
  out <- tempfile("anchor-outside-")
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  # If anything above the scratch dir were a checkout this would test nothing.
  expect_error(find_repo_root(out), "not inside an EdgeScreener checkout")

  old <- setwd(out)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  calls$log <- character(0)
  runs <- list(
    run_module1        = function() mods$run_module1(TICKERS),
    # Tickers passed in, so the module has no file to read before its price
    # pull: it has to look for the checkout first, on purpose.
    run_module2        = function() mods$run_module2(TICKERS),
    run_module_polygon = function() mods$run_module_polygon(TICKERS),
    run_module3        = function() mods$run_module3(TICKERS),
    run_module4        = function() mods$run_module4())
  for (nm in names(runs))
    expect_error(offline(suppressMessages(runs[[nm]]())),
                 "not inside an EdgeScreener checkout", info = nm)
  # Nothing fetched, so no budget spent on a run that could not be saved...
  expect_identical(calls$log, character(0))
  # ...and nothing created: no data/, no app/, no output/.
  expect_identical(tree(out), character(0))
})

# ── Each module's bootstrap, in a fresh process ──────────────────────────────
#
# Every module finds R/00_utils.R by itself when nothing has loaded it yet,
# which is the state of every fresh Rscript and so of the nightly. Within this
# suite something has always loaded it already, so the stanza at the top of
# each module never actually runs here. A clean process is the only place to
# test it.

# The Rscript of the R running this suite, not whichever is first on PATH: the
# subprocess has to load the same library as the run that is checking it.
RSCRIPT      <- file.path(R.home("bin"), "Rscript")
have_rscript <- file.exists(RSCRIPT)

bootstrap_files <- c("01_fundamentals.R", "02_momentum.R", "02b_polygon.R",
                     "03_data.R", "04_master_score.R", "05_backtest.R")

bootstrap_probe <- function(cwd) {
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script), add = TRUE)
  writeLines(c(
    "SOURCED_BY_MASTER <- TRUE",
    "helpers <- c('repo_file', 'find_repo_root', 'corporate_action',",
    "             'merge_history', 'write_history_or_keep')",
    "for (f in commandArgs(TRUE)) {",
    "  suppressWarnings(rm(list = helpers, envir = globalenv()))",
    "  r <- tryCatch({",
    "    suppressMessages(suppressPackageStartupMessages(source(f, local = new.env())))",
    "    paste('ROOT', find_repo_root())",
    "  }, error = function(e) paste('ERROR', conditionMessage(e)))",
    "  cat(basename(f), r, sep = '\\t'); cat('\\n')",
    "}"), script)
  old <- setwd(cwd)
  on.exit(setwd(old), add = TRUE)
  out <- suppressWarnings(system2(
    RSCRIPT, c(shQuote(script), shQuote(repo_path("R", bootstrap_files))),
    stdout = TRUE, stderr = FALSE))
  rows <- strsplit(grep("\t", out, value = TRUE, fixed = TRUE), "\t", fixed = TRUE)
  stats::setNames(vapply(rows, `[`, "", 2), vapply(rows, `[`, "", 1))
}

test_that("each module finds its own checkout from R/ in a fresh process", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(have_rscript, paste("no Rscript at", RSCRIPT))
  # The real R/, read-only: sourcing runs nothing while SOURCED_BY_MASTER is set.
  before <- tree(repo_path("R"))
  got <- bootstrap_probe(repo_path("R"))
  expect_setequal(names(got), bootstrap_files)
  for (f in bootstrap_files)
    expect_identical(unname(got[f]), paste("ROOT", real_root), info = f)
  # And loading a module creates nothing beside it.
  expect_identical(tree(repo_path("R")), before)
})

test_that("each module refuses to load outside a checkout, in a fresh process", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(have_rscript, paste("no Rscript at", RSCRIPT))
  out <- tempfile("anchor-boot-")
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  got <- bootstrap_probe(out)
  expect_setequal(names(got), bootstrap_files)
  for (f in bootstrap_files)
    expect_match(got[[f]], "^ERROR not inside an EdgeScreener checkout", info = f)
  expect_identical(tree(out), character(0))
})

# ── R/05_run_all.R and the README's command ─────────────────────────────────
#
# Both run in a scratch checkout whose R/ mirrors the real one name for name.
# The five modules are stand-ins that only record being called, and that keep
# the real modules' contract of running themselves when sourced without
# SOURCED_BY_MASTER. install_packages.R is replaced because the real one
# installs from CRAN. Everything else in R/ is a real copy, 05_run_all.R
# included, since that file is the subject.

ONCE_EACH <- c("run_module1()", "run_module2(AAA,BBB)",
               "run_module_polygon(AAA,BBB)", "run_module3(AAA,BBB)",
               "run_module4()")

STAND_INS <- c("01_fundamentals.R" = "run_module1", "02_momentum.R" = "run_module2",
               "02b_polygon.R" = "run_module_polygon", "03_data.R" = "run_module3",
               "04_master_score.R" = "run_module4")

make_stub_checkout <- function() {
  root <- tempfile("anchor-runall-")
  for (d in c("R", "data", "app")) dir.create(file.path(root, d), recursive = TRUE)
  root <- normalizePath(root, winslash = "/")
  log <- deparse(file.path(root, "calls.log"))
  # What the README's command selects, by the README's own pattern.
  for (f in list.files(repo_path("R"), pattern = "[.]R$")) {
    dest <- file.path(root, "R", f)
    if (f %in% names(STAND_INS)) {
      fn <- STAND_INS[[f]]
      writeLines(c(
        sprintf("%s <- function(tickers = NULL) {", fn),
        sprintf("  cat('%s(', paste(tickers, collapse = ','), ')\\n', sep = '', file = %s, append = TRUE)",
                fn, log),
        "  data.frame(symbol = c('AAA', 'BBB'))",
        "}",
        sprintf("if (!exists('SOURCED_BY_MASTER')) %s()", fn)), dest)
    } else if (f == "install_packages.R") {
      writeLines("# stand-in: the real one installs missing packages from CRAN", dest)
    } else {
      file.copy(repo_path("R", f), dest)
    }
  }
  root
}

called <- function(root) {
  f <- file.path(root, "calls.log")
  if (file.exists(f)) readLines(f) else character(0)
}

readme_cmd <- local({
  l <- grep('list\\.files\\(\\s*"R"', readLines(repo_path("README.md"), warn = FALSE),
            value = TRUE)
  if (length(l) == 1 && grepl("^\\s*Rscript -e '.*'\\s*$", l))
    sub("^\\s*Rscript -e '(.*)'\\s*$", "\\1", l) else NA_character_
})

test_that("the stand-in checkout mirrors the real R/", {
  # Guards the two blocks below: a renamed module would otherwise be copied
  # for real and run live from them.
  expect_true(all(names(STAND_INS) %in% list.files(repo_path("R"), pattern = "[.]R$")))
  expect_false(is.na(readme_cmd), info = "README's Rscript -e command not found")
})

test_that("the README's command runs each module exactly once", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(have_rscript, paste("no Rscript at", RSCRIPT))
  skip_if(is.na(readme_cmd), "README's Rscript -e command not found")
  root <- make_stub_checkout()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  before <- tree(root)

  old <- setwd(root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  out <- suppressWarnings(system2(RSCRIPT, c("-e", shQuote(readme_cmd)),
                                  stdout = TRUE, stderr = TRUE))
  expect_null(attr(out, "status"), info = paste(out, collapse = "\n"))
  # Sourcing 05_run_all.R along with everything else in R/ must not run the
  # pipeline. Before 2026-12 it ran modules 1-3 here, and the command then ran
  # them again.
  expect_identical(called(root), ONCE_EACH)
  expect_identical(setdiff(tree(root), before), "calls.log")
})

test_that("R/05_run_all.R runs each module once, from the root, R/ or app/, and writes nothing", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(have_rscript, paste("no Rscript at", RSCRIPT))
  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  for (sub in c(".", "R", "app")) {
    root <- make_stub_checkout()
    before <- tree(root)
    setwd(file.path(root, sub))
    out <- suppressWarnings(system2(RSCRIPT, shQuote(file.path(root, "R", "05_run_all.R")),
                                    stdout = TRUE, stderr = TRUE))
    setwd(old)
    expect_null(attr(out, "status"), info = paste(c(sub, out), collapse = "\n"))
    expect_identical(called(root), ONCE_EACH, info = sub)
    # It writes nothing of its own: no data/meta.rds claiming n_stocks = 0, no
    # output/ tree, and no parallel R/data/.
    expect_identical(setdiff(tree(root), before), "calls.log", info = sub)
    unlink(root, recursive = TRUE)
  }
})

# ── And the live book was never touched ─────────────────────────────────────

test_that("data/ and app/ are byte-identical to how this file found them", {
  # Last on purpose: it covers every block above.
  after <- book_md5()
  expect_gt(length(book_before), 10L)
  expect_identical(names(after), names(book_before))
  expect_identical(unname(after), unname(book_before))
})
