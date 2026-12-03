# Overlapping forward windows, and the three significance paths that ignored
# them.
#
# run_backtest, run_component_diagnostic and run_reversal_test each divided by
# sqrt(n) as though their rebalances were independent draws. They are not: a
# HOLD_DAYS forward window rebalanced every REBAL_DAYS shares HOLD_DAYS -
# REBAL_DAYS of its days with the next one, so at 63/21 each window overlaps the
# next two and 28 rebalances are worth roughly 9 or 10 independent observations.
# Every t on those paths was inflated by about sqrt(1.7), and `significant` and
# the app's verdict both branched at a hard |t| > 2.
#
# The correction was not missing for want of machinery. nw_vif() already existed
# -- defined inside run_equity_curve, where the other three functions could not
# see it, which is the whole reason the equity path published nw_vif_vs_univ and
# excess_t_nw while the IC path published nothing. Hoisting it to file scope is
# the fix; these tests hold the hoist to being behaviour-preserving on the
# equity path and the new columns to being arithmetically right.

pkgs_ok  <- have_pkgs("dplyr", "readr", "tibble", "tidyr", "glue")
pkgs_why <- missing_pkgs("dplyr", "readr", "tibble", "tidyr", "glue")

if (pkgs_ok) {
  suppressMessages({ library(dplyr); library(readr); library(tibble) })
  SOURCED_BY_MASTER <- TRUE
  suppressMessages(try(source(repo_path("R", "05_backtest.R"), local = TRUE), silent = TRUE))
}

test_that("nw_vif is reachable from outside run_equity_curve", {
  skip_if_not(pkgs_ok, pkgs_why)
  # The defect was one of scope, so this is the assertion that pins the fix.
  expect_true(exists("nw_vif"))
  expect_true(exists("overlap_t"))
  expect_true(exists("OVERLAP_LAG"))
})

test_that("hoisting nw_vif did not change what the equity path publishes", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("nw_vif"), "05_backtest.R not sourced")
  pc <- repo_path("data", "backtest_equity.csv")
  ps <- repo_path("data", "backtest_equity_stats.csv")
  skip_if_not(file.exists(pc) && file.exists(ps), "equity curve not generated yet")
  curve <- read_csv(pc, show_col_types = FALSE)
  m <- read_csv(ps, show_col_types = FALSE) %>% filter(series == "model")
  skip_if(nrow(m) != 1, "no model row")
  skip_if_not(all(c("nw_vif_vs_univ", "nw_vif_vs_spy") %in% names(m)), "VIFs not published")
  # The file-scope function must reproduce the shipped figures exactly, not
  # approximately: anything else means the move changed a published number.
  expect_equal(nw_vif(curve$model_ret - curve$univ_ret), m$nw_vif_vs_univ, tolerance = 1e-12)
  expect_equal(nw_vif(curve$model_ret - curve$spy_ret),  m$nw_vif_vs_spy,  tolerance = 1e-12)
})

test_that("the overlap lag is the geometry, not a fitted choice", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("OVERLAP_LAG"), "05_backtest.R not sourced")
  # A window overlaps the next ceiling(hold/rebal) - 1 windows and no more.
  expect_equal(OVERLAP_LAG, max(1L, as.integer(ceiling(HOLD_DAYS / REBAL_DAYS)) - 1L))
  expect_gte(OVERLAP_LAG, 1L)
  # And it has to be small enough to estimate from the rebalance count.
  expect_lt(OVERLAP_LAG, 10L)
})

test_that("overlap_t leaves an independent series alone and deflates a dependent one", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("overlap_t"), "05_backtest.R not sourced")

  # An iid series: the inflation is near 1, so the corrected t is near the raw.
  set.seed(11)
  iid <- rnorm(400, mean = 0.05)
  a <- overlap_t(iid)
  expect_lt(abs(a$vif - 1), 0.25)
  expect_lt(abs(a$t_nw - a$t) / abs(a$t), 0.15)

  # A series built the way overlapping windows build one: each observation is
  # the mean of OVERLAP_LAG + 1 consecutive shocks, so consecutive observations
  # genuinely share their inputs. The inflation must exceed 1 and the corrected
  # t must be the smaller of the two.
  set.seed(12)
  sh <- rnorm(1000, mean = 0.05)
  w  <- OVERLAP_LAG + 1L
  ov <- vapply(seq_len(length(sh) - w + 1L), function(i) mean(sh[i:(i + w - 1L)]), numeric(1))
  b <- overlap_t(ov)
  expect_gt(b$vif, 1.2)
  expect_lt(abs(b$t_nw), abs(b$t))

  # Degenerate inputs give NA rather than a number, on every field.
  expect_true(is.na(overlap_t(c(1, 2))$t))
  expect_true(is.na(overlap_t(rep(3, 50))$t))        # zero variance
  expect_true(is.na(overlap_t(numeric(0))$t))
  # Too short to estimate the inflation: the raw t survives, the correction
  # does not, and the NA is what tells a reader the substitution happened.
  short <- overlap_t(c(1, 2, 3))
  expect_false(is.na(short$t))
  expect_true(is.na(short$t_nw))
})

test_that("overlap_t matches a Newey-West Bartlett computed independently", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("overlap_t"), "05_backtest.R not sourced")
  set.seed(13)
  x <- as.numeric(stats::filter(rnorm(300), c(0.6, 0.3), method = "convolution", sides = 1))
  x <- x[!is.na(x)] + 0.1
  q <- OVERLAP_LAG
  # Bartlett kernel written out longhand, from the definition.
  n <- length(x); xc <- x - mean(x)
  g <- function(k) sum(xc[seq_len(n - k)] * xc[seq_len(n - k) + k]) / n
  v <- g(0); for (k in seq_len(q)) v <- v + 2 * (1 - k / (q + 1)) * g(k)
  expect_equal(overlap_t(x)$vif, v / g(0), tolerance = 1e-10)
  expect_equal(overlap_t(x)$t_nw,
               (mean(x) / (sd(x) / sqrt(n))) / sqrt(v / g(0)), tolerance = 1e-10)
})

test_that("the component flag is set from the corrected statistic", {
  skip_if_not(pkgs_ok, pkgs_why)
  src <- paste(readLines(repo_path("R", "05_backtest.R"), warn = FALSE), collapse = "\n")
  # The flag drives an unqualified claim on the page, so it must not be taken
  # on the uncorrected figure. Pinned as source text because reproducing the
  # whole walk-forward loop here would take minutes and test the loop, not this.
  expect_match(src, "significant = !is.na(dplyr::coalesce(t_stat_nw, t_stat)) &",
               fixed = TRUE)
  expect_false(grepl("significant = !is.na(t_stat) & abs(t_stat) > 2", src, fixed = TRUE))
  # The reversal path keeps its Bonferroni bar and compares the corrected t.
  expect_match(src, "ic_t_cmp    = dplyr::coalesce(ic_t_nw, ic_t)", fixed = TRUE)
  expect_false(grepl("significant = !is.na(ic_t) & abs(ic_t) > REVERSAL_T_BAR", src, fixed = TRUE))
})

# ── the app's fallback, both arms ──────────────────────────────────────────
#
# A book written before the correction existed carries neither new column, so
# the app falls back to the uncorrected t and says so. That branch would
# otherwise be dead code nobody ever ran -- which is how a page ends up quoting
# a number nobody computed. Rather than grep for it, the derivation block is
# lifted out of app.R and evaluated against both shapes of input.
# The absence of the block is the defect, so a missing block FAILS rather than
# skips. Written the other way round first, reverting app.R turned both of the
# tests below into silent skips -- 12 assertions vanished with zero failures,
# which reads exactly like a pass. The only condition that justifies a skip
# here is app/app.R not being present at all.
app_ic_block <- function() {
  txt <- readLines(repo_path("app", "app.R"), warn = FALSE)
  a <- grep("^      num_or_na <- function\\(x\\) \\{", txt)
  b <- grep("^      mom_ic_sig <- ", txt)
  if (length(a) != 1 || length(b) != 1 || b <= a) return(NULL)
  paste(txt[a:b], collapse = "\n")
}

test_that("the app's verdict statistic is derived from app.R's own code, both arms", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(file.exists(repo_path("app", "app.R")), "app.R absent")
  blk <- app_ic_block()
  expect_false(is.null(blk),
               label = "app.R derives an overlap-corrected verdict statistic")
  if (is.null(blk)) return(invisible(NULL))

  run <- function(h) {
    e <- new.env(parent = globalenv()); assign("h", h, envir = e)
    eval(parse(text = blk), envir = e)
    list(corr = get("ic_corr", envir = e), used = get("ic_t_used", envir = e),
         vif = get("ic_vif", envir = e), sig = get("mom_ic_sig", envir = e))
  }

  # Arm 1: a current book. The verdict takes the corrected figure, and that
  # figure is below 2 where the raw one is above it -- the exact case that made
  # the page assert a result it did not have.
  now <- run(data.frame(ic_t_stat = 2.5876, ic_t_stat_nw = 1.7800, ic_nw_vif = 2.1030))
  expect_true(now$corr)
  expect_equal(now$used, 1.78)
  expect_equal(now$vif, 2.103)
  # The point of this arm is that the two statistics fall on OPPOSITE sides of
  # the bar, so the correction changes the verdict. Asserted through the block's
  # own output: `sig` is the bar app.R applies, and re-running the same block
  # with the corrected column absent shows what it would have decided without
  # it. This was `expect_gt(abs(2.5876), 2)` -- two literals, which no change to
  # app.R or the pipeline could ever fail.
  expect_lt(abs(now$used), 2)
  expect_false(now$sig)                       # the verdict goes the honest way
  raw_only <- run(data.frame(ic_t_stat = 2.5876))
  expect_equal(raw_only$used, 2.5876)
  expect_true(raw_only$sig)                   # where the uncorrected one would not have

  # Arm 2: a book from before the columns existed. Falls back, and says so by
  # leaving ic_corr FALSE rather than presenting the raw figure as corrected.
  old <- run(data.frame(ic_t_stat = 2.5876))
  expect_false(old$corr)
  expect_equal(old$used, 2.5876)
  expect_true(is.na(old$vif))

  # Arm 3: the columns are present but empty, which a partial run can produce.
  # This must behave as the fallback, not propagate an NA into the comparison.
  na <- run(data.frame(ic_t_stat = 2.5876, ic_t_stat_nw = NA_real_, ic_nw_vif = NA_real_))
  expect_false(na$corr)
  expect_equal(na$used, 2.5876)
})

test_that("both sides of the IC verdict carry the overlap caveat", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(file.exists(repo_path("app", "app.R")), "app.R absent")
  txt <- readLines(repo_path("app", "app.R"), warn = FALSE)
  a <- grep("^      honest <- if \\(!mom_ic_sig\\)", txt)
  b <- grep("^      tagList\\(stats, tbl, honest\\)", txt)
  # Same reasoning as above: not finding the verdict means it no longer branches
  # on ic_t_used, which is the thing under test, so this fails rather than skips.
  expect_length(a, 1L)
  expect_length(b, 1L)
  if (length(a) != 1 || length(b) != 1 || b <= a) return(invisible(NULL))
  blk <- txt[a:b]
  # The affirmative branch used to be a single unqualified sentence. A caveat
  # that renders only when the answer is unflattering is not a caveat, so the
  # note has to appear on both sides of the if.
  expect_equal(sum(grepl("overlap_note", blk, fixed = TRUE)), 2L)
  # And the verdict must branch on the corrected statistic, not the raw one.
  expect_false(any(grepl("abs(h$ic_t_stat) < 2", blk, fixed = TRUE)))
})
