# Two sentences on the live page whose numbers were produced by code that could
# not state them coherently.
#
# 1. The bottom-quintile leverage decomposition. bt_leverage_share() is
#    (beta - 1) * mkt_cagr / excess -- a ratio with the excess in its
#    denominator, guarded only against excess <= 0.005 and never against a
#    value above 1. The prose it fed said "accounts for X of those Y points,
#    leaving about Z", which presupposes X <= Y. On the shipped book the
#    leverage term is 3.7 points against an excess of 1.7, so the page read
#    "accounts for 3.7 of those 1.7 points, leaving about -2.0".
#
#    The arithmetic was never wrong. The decomposition is exact and -2.0 is a
#    real quantity: the amount the ranking gave back against what the market
#    exposure alone would have earned. So capping the share at 1 would have
#    deleted a true and unflattering result instead of fixing anything. Only
#    the template was wrong.
#
# 2. The session-gate disclaimer printed formation_days + hold_days as "N
#    trading days of history" -- 189. That is the window ONE rebalance needs.
#    28 rebalances 21 trading days apart span 126 + 27*21 + 63 = 756, so the
#    paragraph written to be legally careful understated its own sample
#    fourfold, under a comment promising the numbers were derived so they could
#    not be wrong.
#
# Both are checked by evaluating app.R's own code rather than by grepping it,
# and a block that cannot be found FAILS rather than skips -- a skip reads as a
# pass, and that mistake was already made once in this suite today.

pkgs_ok  <- have_pkgs("readr", "dplyr")
pkgs_why <- missing_pkgs("readr", "dplyr")

if (pkgs_ok) suppressMessages({ library(readr); library(dplyr) })

app_lines <- function() readLines(repo_path("app", "app.R"), warn = FALSE)

# Pull one R expression out of app.R by its first and last line, strip a
# trailing comma left by the surrounding call, and brace it so an
# `if (...) \n else` chain parses at top level.
extract_block <- function(txt, start_pat, end_pat) {
  a <- grep(start_pat, txt)
  if (length(a) != 1) return(NULL)
  b <- grep(end_pat, txt)
  b <- b[b >= a]
  if (!length(b)) return(NULL)
  blk <- txt[a:b[1]]
  blk[length(blk)] <- sub(",\\s*$", "", blk[length(blk)])
  paste(c("{", blk, "}"), collapse = "\n")
}

test_that("the leverage sentence states a share above 1 instead of printing a part larger than the whole", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(file.exists(repo_path("app", "app.R")), "app.R absent")
  txt <- app_lines()
  code <- extract_block(txt,
                        "if \\(!is\\.na\\(q5_lev_sh\\) && q5_lev_sh > 1\\)",
                        "^\\s+else \"\",?\\s*$")
  # Not finding the band means the share > 1 case is unhandled again, which is
  # the defect. Fail, do not skip.
  expect_false(is.null(code), label = "app.R carries a q5_lev_sh > 1 band")
  if (is.null(code)) return(invisible(NULL))

  say <- function(share, excess, beta = 1.3009, mkt = 0.124553) {
    e <- new.env(parent = globalenv())
    assign("q5_lev_sh", share,          envir = e)
    assign("q5x",       excess,         envir = e)
    assign("q5_lev",    share * excess, envir = e)
    assign("q5_beta",   beta,           envir = e)
    assign("b_cagr",    mkt,            envir = e)
    gsub("[[:space:]]+", " ", eval(parse(text = code), envir = e))
  }

  # The shipped book. Share 2.16, so the old template produced the incoherent
  # sentence; the new band must not reproduce its shape.
  hot <- say(2.1553, 0.017387)
  expect_false(grepl("of those", hot, fixed = TRUE),
               label = "share > 1 does not use the part-of-whole template")
  expect_false(grepl("leaving about -", hot, fixed = TRUE),
               label = "share > 1 does not print a negative remainder")
  expect_match(hot, "less than its market exposure alone would have earned")
  expect_match(hot, "ranking itself cost about 2.0 points", fixed = TRUE)
  # And it must not understate: the figure quoted as the leverage term is the
  # full 3.7, not something clipped to the 1.7 excess.
  expect_match(hot, "worth 3.7 points on its own", fixed = TRUE)

  # The band that legitimately decomposes: part <= whole, remainder positive.
  mid <- say(0.75, 0.05)
  expect_match(mid, "of those")
  expect_false(grepl("leaving about -", mid, fixed = TRUE))

  # Mostly not leverage.
  low <- say(0.25, 0.15)
  expect_match(low, "most of it is not market exposure", fixed = TRUE)

  # beta < 1: leverage worked against the control, so the margin is understated
  # rather than inflated. This case used to render nothing at all, which read as
  # "no comment on leverage" in the one case where leverage favours the ranking.
  neg <- say(-0.2, 0.05, beta = 0.94)
  expect_true(nzchar(trimws(neg)), label = "a share at or below zero still says something")
  expect_match(neg, "worked against it", fixed = TRUE)

  # Every band must be mutually exclusive and total: no input falls through to
  # the empty string except a genuine NA.
  for (sh in c(-5, -0.01, 0, 0.01, 0.5, 0.500001, 1, 1.0001, 50)) {
    out <- say(sh, 0.05)
    expect_true(nzchar(trimws(out)), info = sprintf("share %s produced no sentence", sh))
  }
  expect_false(nzchar(trimws(say(NA_real_, 0.05))))
})

test_that("bt_leverage_share is left as an exact ratio, not capped", {
  skip_if_not(pkgs_ok, pkgs_why)
  g <- repo_path("app", "global.R")
  skip_if_not(file.exists(g), "global.R absent")
  e <- new.env(parent = globalenv())
  src <- readLines(g, warn = FALSE)
  a <- grep("^bt_leverage_share <- function", src)
  expect_length(a, 1L)
  if (length(a) != 1) return(invisible(NULL))
  b <- a + which(grepl("^\\}", src[(a + 1):(a + 12)]))[1]
  eval(parse(text = paste(src[a:b], collapse = "\n")), envir = e)
  f <- get("bt_leverage_share", envir = e)
  # The ratio must keep reporting above 1. Clipping it here would silently
  # change the page's meaning rather than the page's words, and would discard
  # the only figure that shows the ranking losing ground.
  # The formula, not a transcribed constant: a copied figure tests my typing.
  expect_equal(f(1.300879, 0.124553, 0.017387),
               (1.300879 - 1) * 0.124553 / 0.017387)
  expect_gt(f(1.300879, 0.124553, 0.017387), 2)
  # Its documented guard, both sides of the boundary.
  expect_true(is.na(f(1.3, 0.12, 0.005)))
  expect_false(is.na(f(1.3, 0.12, 0.0051)))
  expect_true(is.na(f(1.3, 0.12, NA_real_)))
  expect_true(is.na(f(c(1.3, 1.4), 0.12, 0.05)))   # non-scalar
  # beta below 1 gives a negative share rather than NA.
  expect_lt(f(0.94, 0.124553, 0.05), 0)
})

test_that("the disclaimer reports the period the test covers, not one rebalance's window", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(file.exists(repo_path("app", "app.R")), "app.R absent")
  txt <- app_lines()

  # formation + hold must no longer be fed to the disclaimer as a span. It is
  # the window one rebalance needs; the sample is about four times longer.
  gate <- grep("In out-of-sample testing across", txt)
  expect_length(gate, 1L)
  if (length(gate) != 1) return(invisible(NULL))
  near <- txt[gate:min(gate + 6L, length(txt))]
  expect_false(any(grepl("formation_days + h$hold_days", near, fixed = TRUE)),
               label = "the disclaimer no longer sums formation and hold as a span")
  expect_false(any(grepl("trading days of history", near, fixed = TRUE)),
               label = "the wrong quantity is gone rather than rescaled")

  # The span now comes from the rebalance dates, so check it against the file.
  p <- repo_path("app", "backtest_ic.csv")
  skip_if_not(file.exists(p), "backtest_ic.csv not generated yet")
  ic <- read_csv(p, show_col_types = FALSE)
  expect_true("rebalance_date" %in% names(ic))
  d <- suppressWarnings(as.Date(ic$rebalance_date)); d <- d[!is.na(d)]
  expect_gt(length(d), 1L)

  code <- extract_block(txt, "^\\s+span <- local\\(\\{", "^\\s+\\}\\)\\s*$")
  expect_false(is.null(code), label = "app.R derives the span from the rebalance dates")
  if (is.null(code)) return(invisible(NULL))
  e <- new.env(parent = globalenv())
  assign("bt_ic", ic, envir = e)
  eval(parse(text = code), envir = e)
  span <- get("span", envir = e)
  expect_match(span, format(min(d), "%B %Y"), fixed = TRUE)
  expect_match(span, format(max(d), "%B %Y"), fixed = TRUE)

  # Absent or unusable input yields an empty string, not an error and not a
  # fabricated range. Both arms exercised.
  for (bad in list(NULL, ic[0, ], data.frame(x = 1),
                   data.frame(rebalance_date = c(NA, NA)))) {
    e2 <- new.env(parent = globalenv()); assign("bt_ic", bad, envir = e2)
    eval(parse(text = code), envir = e2)
    expect_identical(get("span", envir = e2), "")
  }
})

test_that("the disclaimer quotes the same t-statistic the verdict is taken on", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(file.exists(repo_path("app", "app.R")), "app.R absent")
  txt <- app_lines()
  code <- extract_block(txt, "^\\s+t_show <- if \\(!is\\.null\\(h\\)",
                        "else h\\$ic_t_stat\\s*$")
  expect_false(is.null(code), label = "the disclaimer prefers the corrected t")
  if (is.null(code)) return(invisible(NULL))
  pick <- function(h) {
    e <- new.env(parent = globalenv()); assign("h", h, envir = e)
    eval(parse(text = code), envir = e); get("t_show", envir = e)
  }
  # Corrected where present, raw where not, raw where present but empty.
  expect_equal(pick(data.frame(ic_t_stat = 2.5876, ic_t_stat_nw = 1.78)), 1.78)
  expect_equal(pick(data.frame(ic_t_stat = 2.5876)), 2.5876)
  expect_equal(pick(data.frame(ic_t_stat = 2.5876, ic_t_stat_nw = NA_real_)), 2.5876)
})
