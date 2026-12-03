# Valuation scoring, and what a missing component is allowed to do.
#
# Until 2026-12-03 each of the five fundamental components was a case_when with
# an `is.na(x) ~ 50` branch, under a comment reading "using real data now (not
# NA fallbacks)". The blend was a plain weighted sum, so every component had to
# produce a number whether or not it had an input, and 50 is not neutral on an
# axis whose lowest real score is 15. Measured on the 2026-12-02 book: 37 names
# had no pe_ratio and were handed 50, while 74 names with a MEASURED P/E at or
# above 35 were given 25. Having no earnings data outranked being known to be
# expensive, on a quarter of the score.
#
# The valuation component was also six buckets over a quantity running from 5.8
# to 8404, which put 47% of priced names on one value.

pkgs_ok  <- have_pkgs("dplyr")
pkgs_why <- missing_pkgs("dplyr")

if (pkgs_ok) {
  suppressMessages(library(dplyr))
  fund_src <- readLines(repo_path("R", "01_fundamentals.R"), warn = FALSE)
  fe <- new.env()
  # Evaluate only top-level assignments: sourcing this file would run the
  # fundamentals pull.
  for (x in parse(text = paste(fund_src, collapse = "\n")))
    if (is.call(x) && as.character(x[[1]])[1] %in% c("<-", "=")) try(eval(x, fe), silent = TRUE)
}
have_blend <- function() {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("fundamental_blend", envir = fe),
              "fundamental_blend not defined in R/01_fundamentals.R")
  TRUE
}

test_that("the weights are named for real components and sum to 1", {
  have_blend()
  w <- get("FUNDAMENTAL_WEIGHTS", envir = fe)
  expect_equal(sum(w), 1)
  expect_setequal(names(w), c("pe_score", "pb_score", "roe_score",
                              "margin_score", "analyst_score"))
  expect_true(all(w > 0))
})

test_that("a missing component abstains instead of voting 50", {
  have_blend()
  fb <- get("fundamental_blend", envir = fe)
  w  <- get("FUNDAMENTAL_WEIGHTS", envir = fe)

  # Every component present: a plain weighted mean.
  full <- data.frame(pe_score = 40, pb_score = 40, roe_score = 40,
                     margin_score = 40, analyst_score = 40)
  expect_equal(fb(full)$fundamental_score, 40)
  expect_equal(fb(full)$fundamental_coverage, 1)

  # pe_score missing, everything else at 90. Renormalised this is 90. The old
  # blend produced 0.25*50 + 0.75*90 = 80, so this single number is the whole
  # regression: if a 50 is still being substituted, it reads 80.
  gap <- data.frame(pe_score = NA_real_, pb_score = 90, roe_score = 90,
                    margin_score = 90, analyst_score = 90)
  expect_equal(fb(gap)$fundamental_score, 90)
  expect_equal(fb(gap)$fundamental_coverage, 1 - w[["pe_score"]])
  expect_false(isTRUE(all.equal(fb(gap)$fundamental_score, 80)))

  # The same, below the midpoint, so the test cannot pass by coincidence of a
  # value that happens to sit at 50.
  low <- data.frame(pe_score = NA_real_, pb_score = 10, roe_score = 10,
                    margin_score = 10, analyst_score = 10)
  expect_equal(fb(low)$fundamental_score, 10)   # old blend: 0.25*50 + 0.75*10 = 20
  expect_false(isTRUE(all.equal(fb(low)$fundamental_score, 20)))
})

test_that("coverage is the available weight, and nothing is scored from nothing", {
  have_blend()
  fb <- get("fundamental_blend", envir = fe)
  w  <- get("FUNDAMENTAL_WEIGHTS", envir = fe)
  d <- data.frame(pe_score = c(50, NA, NA), pb_score = c(50, 50, NA),
                  roe_score = c(50, 50, NA), margin_score = c(50, 50, NA),
                  analyst_score = c(50, NA, NA))
  out <- fb(d)
  expect_equal(out$fundamental_coverage[1], 1)
  expect_equal(out$fundamental_coverage[2],
               sum(w[c("pb_score", "roe_score", "margin_score")]))
  expect_equal(out$fundamental_coverage[3], 0)
  # No component at all means no score, not a score invented from an empty sum.
  # rowSums of nothing is 0, which would publish a confident 0.00.
  expect_true(is.na(out$fundamental_score[3]))
  expect_false(isTRUE(all.equal(out$fundamental_score[3], 0)))
  # Non-finite is treated as missing too, not propagated into the sum.
  expect_true(is.finite(fb(data.frame(pe_score = Inf, pb_score = 30, roe_score = 30,
                                      margin_score = 30, analyst_score = 30))$fundamental_score))
})

test_that("a component column going missing is a failure, not a silent pass", {
  have_blend()
  fb <- get("fundamental_blend", envir = fe)
  # A renamed or dropped component must stop here. Quietly blending the four
  # that remain would publish a score whose weights no longer sum to what the
  # page says they do.
  expect_error(fb(data.frame(pe_score = 50, pb_score = 50, roe_score = 50,
                             margin_score = 50)),
               "analyst_score")
})

# ── the valuation component itself ───────────────────────────────────────────

# Lift the two real expressions rather than restating them, so the test cannot
# agree with its own copy of the formula.
pe_expr <- function() {
  code <- sub("#.*$", "", fund_src)
  a <- grep("^\\s*earnings_yield = ", code)
  b <- grep("^\\s*pe_score = round\\(100 \\* dplyr::percent_rank", code)
  expect_length(a, 1L)
  expect_length(b, 1L)
  if (length(a) != 1L || length(b) != 1L)
    stop("could not locate the valuation expressions in R/01_fundamentals.R")
  lines <- trimws(code[a:b])
  lines <- lines[nzchar(lines)]
  txt <- paste(lines, collapse = " ")
  txt <- sub(",\\s*$", "", txt)
  paste0("dplyr::mutate(d, ", txt, ")")
}
score_pe <- function(pe_ratio) {
  d <- data.frame(pe_ratio = pe_ratio)
  eval(parse(text = pe_expr()), envir = list2env(list(d = d), parent = globalenv()))
}

test_that("valuation is scored continuously, not in buckets", {
  have_blend()
  # A realistic spread, including the 8404x outlier the old buckets drowned in.
  pe <- c(5.8, 9, 12, 14.9, 15.1, 17, 19.9, 22, 26, 31, 36, 44, 60, 120, 400, 8404)
  s  <- score_pe(pe)$pe_score
  # Six buckets gave at most 6 distinct values over this input.
  expect_gt(length(unique(s)), 12L)
  # The old cliff: 14.9 scored 90 and 15.1 scored 75, while 15.1 and 19.9 tied.
  i <- function(v) which(abs(pe - v) < 1e-9)
  expect_lt(abs(s[i(14.9)] - s[i(15.1)]), 15)
  expect_false(isTRUE(all.equal(s[i(15.1)], s[i(19.9)])))
  # 36x and 8404x were both scored 25.
  expect_false(isTRUE(all.equal(s[i(36)], s[i(8404)])))
})

test_that("cheaper scores higher, and negative earnings sort to the bottom", {
  have_blend()
  pe <- c(8, 15, 25, 40, 90, 500, 8404)
  s  <- score_pe(pe)$pe_score
  # Monotone decreasing in P/E across positive earnings.
  expect_equal(order(s, decreasing = TRUE), seq_along(pe))

  # A loss-making company is not the cheapest name in the universe. Ranking on
  # P/E itself would sort -5 below every positive value and so to the TOP of a
  # cheapness ranking; the reciprocal puts it where it belongs without a
  # special case.
  mixed <- c(-5, -1000, 8, 15, 500)
  sm <- score_pe(mixed)$pe_score
  expect_true(all(sm[1:2] < min(sm[3:5])))
  # And among loss-makers, a larger loss per share ranks below a smaller one.
  expect_lt(sm[1], sm[2])

  # Missing and zero-earnings inputs abstain rather than landing mid-pack.
  na_in <- score_pe(c(10, NA, 0, 20))$pe_score
  expect_true(is.na(na_in[2]))
  expect_true(is.na(na_in[3]))
})

test_that("one extreme P/E cannot compress the rest of the ranking", {
  have_blend()
  # The failure a continuous transform of P/E would have: a single 8404x name
  # pushes every other name into a narrow band at the top. A percentile is
  # rank-based, so the spread is unchanged by the outlier's magnitude.
  base <- c(8, 12, 18, 25, 40)
  a <- score_pe(c(base, 50))$pe_score[seq_along(base)]
  b <- score_pe(c(base, 8404))$pe_score[seq_along(base)]
  expect_equal(a, b)
  expect_gt(diff(range(b)), 50)
})
