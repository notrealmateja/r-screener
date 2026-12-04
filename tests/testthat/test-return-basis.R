# Returns are TOTAL returns; levels are raw prices.
#
# Until 2026-12-03 daily_ret and spy_ret came from `close`, which subtracts
# each dividend on its ex-date and never adds it back, so the model measured
# price-only return and called it return. Measured over the pipeline's own
# 1095-day window on the real universe, total minus price-only reached +26.3pp
# (PM), +20.8pp (ABBV), +19.8pp (CVX) -- and +1.24pp a YEAR for SPY itself, so
# the benchmark leg had to move with the stock leg or alpha would have been
# overstated by both yields.
#
# The split that makes this safe: RETURNS use `adjusted`, LEVELS keep using
# `close`. A moving average or a Bollinger band is a statement about where the
# price actually traded, and a dividend-adjusted level is not a price anyone
# saw. These tests pin that split, and the guard that decides whether
# `adjusted` is usable at all.
#
# Assertions about the PUBLISHED book live in tools/verify_pipeline.R, not
# here: the nightly runs this suite BEFORE the pipeline, so a basis assertion
# on data/ would read the previous night's file and fail on a book the change
# had not yet regenerated.

pkgs_ok  <- have_pkgs("dplyr")
pkgs_why <- missing_pkgs("dplyr")
if (pkgs_ok) suppressMessages(library(dplyr))

mom_src  <- readLines(repo_path("R", "02_momentum.R"), warn = FALSE)
mom_code <- sub("#.*$", "", mom_src)

one_line <- function(re, what) {
  at <- grep(re, mom_code)
  expect_length(at, 1L)
  if (length(at) != 1L) stop("anchor did not match exactly once: ", what)
  trimws(mom_code[at])
}

test_that("both return legs are computed from adjusted, not close", {
  skip_if_not(pkgs_ok, pkgs_why)
  # Executed, not grepped. The expressions are lifted and run against a frame
  # whose `close` and `adjusted` disagree by a known dividend, so a leg still
  # reading `close` returns the price-only number and fails on the value.
  stock <- one_line("^\\s*daily_ret\\s*=\\s*", "daily_ret")
  spy   <- one_line("^\\s*transmute\\(date, spy_ret = ", "spy_ret")

  # A two-day series: price flat at 100, and a 2.00 dividend goes ex on day 2.
  # Yahoo's shape for that is close flat and adjusted stepped, so the
  # price-only return is 0 and the total return is 2%.
  d <- data.frame(close    = c(100, 100),
                  adjusted = c(98,  100))
  e <- list2env(list(d = d), parent = globalenv())
  got_stock <- eval(parse(text = paste0("dplyr::mutate(d, ", sub(",$", "", stock), ")")),
                    envir = e)$daily_ret[2]
  expect_equal(got_stock, 100/98 - 1, tolerance = 1e-12)
  # The price-only answer, which is what a leg reading `close` produces.
  expect_false(isTRUE(all.equal(got_stock, 0)))

  sdf <- data.frame(date = as.Date("2026-01-01") + 0:1,
                    close = c(100, 100), adjusted = c(98, 100))
  es <- list2env(list(d = sdf), parent = globalenv())
  # The lifted line is `transmute(date, spy_ret = ...)`; give it the frame.
  spy_call <- sub("^transmute\\(", "dplyr::transmute(d, ", sub(",$", "", spy))
  got_spy <- eval(parse(text = spy_call), envir = es)$spy_ret[2]
  expect_equal(got_spy, 100/98 - 1, tolerance = 1e-12)
  expect_false(isTRUE(all.equal(got_spy, 0)))
})

test_that("price levels stay on close, so no comparison crosses the two bases", {
  skip_if_not(pkgs_ok, pkgs_why)
  # Every level indicator must read `close`. If one switched to `adjusted` it
  # would report a band or a moving average at a price that never traded, and
  # would also stop being comparable to the raw close beside it.
  levels <- c("ma20", "ma50", "ma200", "ema12", "ema26", "rsi14",
              "macd_line", "macd_signal", "bb_upper", "bb_lower", "bb_mid",
              "atr14")
  for (nm in levels) {
    # Each of these is assigned twice on purpose -- once where it is computed
    # from the price series, once where the per-ticker summary takes its last
    # value -- so EVERY matching line is checked rather than a chosen one.
    at <- grep(paste0("^\\s*", nm, "\\s*="), mom_code)
    expect_gte(length(at), 1L)
    for (k in at)
      expect_false(grepl("adjusted", mom_code[k], fixed = TRUE),
                   label = paste(nm, "at line", k, "must not read adjusted"))
  }
  # And the one place a level legitimately meets the adjusted series: the
  # published basis factor, which is their ratio.
  expect_match(one_line("^\\s*adj_factor\\s*=\\s*", "adj_factor"),
               "adjusted / close", fixed = TRUE)
})

test_that("a missing adjusted column is fatal, with no fallback basis", {
  skip_if_not(pkgs_ok, pkgs_why)
  # Coalescing onto `close` would restore the old basis with every gate green,
  # which is this repo's recurring failure mode, so absence has to stop the
  # run rather than degrade it.
  at <- grep('if \\(!"adjusted" %in% names\\(prices_raw\\)\\)', mom_code)
  expect_length(at, 1L)
  nxt <- paste(mom_code[at:min(at + 5L, length(mom_code))], collapse = " ")
  expect_match(nxt, "stop(", fixed = TRUE)
  # No silent fallback anywhere near the return legs.
  expect_false(any(grepl("coalesce\\(adjusted,\\s*close\\)|coalesce\\(close,\\s*adjusted\\)",
                         mom_code)))
})

test_that("the basis guard flags a drifting factor and spares a stepping one", {
  skip_if_not(pkgs_ok, pkgs_why)
  # The guard lifted and executed. It is the piecewise-constancy test: the
  # factor adjusted/close must be flat except for one step per ex-dividend.
  #
  # Note what it deliberately does NOT assert. An earlier draft required
  # adjusted == close on the newest bar. That held for 192 of 193 real symbols
  # and failed persistently for NVDA (factor 0.998404 flat for three years),
  # and 77 of 193 symbols had breached its threshold at some point, so it
  # would have aborted all 195 names on a large share of nights. A constant
  # factor cancels in adjusted/lag(adjusted), so only the SHAPE matters.
  a <- grep("^\\s*basis <- prices_raw", mom_code)
  expect_length(a, 1L)
  if (length(a) != 1L) stop("basis guard not found")
  b <- grep("^\\s*mutate\\(drifting = bars", mom_code)
  expect_length(b, 1L)
  src <- paste(mom_code[a:b], collapse = "\n")

  run_guard <- function(px) {
    e <- new.env(parent = globalenv())
    e$prices_raw <- px
    eval(parse(text = src), envir = e)
    e$basis
  }
  mk <- function(sym, close, adjusted)
    data.frame(symbol = sym, date = as.Date("2024-01-01") + seq_along(close),
               close = close, adjusted = adjusted)

  set.seed(11)
  n <- 300
  px <- runif(n, 50, 150)

  # STEPPING: four ex-dates, flat between. This is a healthy payer.
  f <- rep(c(0.97, 0.98, 0.99, 0.995, 1), times = c(60, 60, 60, 60, 60))
  # DRIFTING: the factor wanders every bar, which is what a series that is not
  # a total-return series looks like.
  fd <- cumprod(c(1, 1 + rnorm(n - 1, 0, 1e-3)))
  # CONSTANT: NVDA's shape. Must be spared -- it cancels in the ratio.
  fc <- rep(0.998404, n)

  # MONTHLY: a 36-dividend schedule over this window, 12% of 300 bars. The
  # closest legitimate case to the threshold, and it must be spared.
  fm <- rep(seq(0.96, 1, length.out = 36), each = ceiling(n / 36))[seq_len(n)]
  # NOISY: moves on about a third of bars. No equity pays a hundred times in
  # three years, so this is not a dividend schedule -- it must be caught. This
  # is the fixture that makes the THRESHOLD load-bearing rather than just the
  # mechanism: without it, any cut below ~95% passes, since DRIFT moves on
  # every bar.
  set.seed(5)
  step_at <- sample(seq_len(n), size = round(0.33 * n))
  fn <- cumprod(ifelse(seq_len(n) %in% step_at, 1 + rnorm(n, 0, 2e-3), 1))

  g <- run_guard(rbind(mk("STEP", px, px * f),
                       mk("DRIFT", px, px * fd),
                       mk("FLAT", px, px * fc),
                       mk("MONTHLY", px, px * fm),
                       mk("NOISY", px, px * fn)))
  got <- setNames(g$drifting, g$symbol)
  expect_false(got[["STEP"]])
  expect_false(got[["FLAT"]])
  expect_false(got[["MONTHLY"]])
  expect_true(got[["DRIFT"]])
  expect_true(got[["NOISY"]])
  # The separation stated as numbers, so a later threshold change has to
  # confront it: the busiest legitimate payer here moves on well under a fifth
  # of its bars, and the noisy series on far more.
  expect_lt(g$moved[g$symbol == "MONTHLY"] / g$bars[g$symbol == "MONTHLY"], 0.15)
  expect_gt(g$moved[g$symbol == "NOISY"]   / g$bars[g$symbol == "NOISY"],   0.15)
  # The stepping payer moves on a handful of bars, not a fifth of them.
  expect_lt(g$moved[g$symbol == "STEP"], 0.05 * g$bars[g$symbol == "STEP"])
  expect_equal(g$moved[g$symbol == "FLAT"], 0L)
})

test_that("a few odd symbols are dropped but a broken feed stops the run", {
  skip_if_not(pkgs_ok, pkgs_why)
  # The shape of the response matters as much as the detection. One strange
  # symbol must not take 195 names down, and a vendor-wide break must not be
  # absorbed by quietly dropping the whole universe.
  at <- grep("^\\s*bad_basis <- basis\\$symbol", mom_code)
  expect_length(at, 1L)
  blk <- paste(mom_code[at:min(at + 14L, length(mom_code))], collapse = " ")
  expect_match(blk, "stop(", fixed = TRUE)
  # The fatal branch is a SHARE of the universe, not a count: a fixed count
  # would fire on a small universe and never on a large one.
  expect_match(blk, "0.20 * max(nrow(basis), 1)", fixed = TRUE)
  # And the non-fatal branch narrows the frame rather than leaving the bad
  # symbols in it.
  expect_match(blk, "filter(!symbol %in% bad_basis)", fixed = TRUE)
})
