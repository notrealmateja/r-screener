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
  skip_if_not(exists("OVERLAP_LAG") && exists("nw_vif"), "05_backtest.R not sourced")
  # Derived from the geometry here rather than copied from the expression in
  # R/05_backtest.R, so the formula is what is under test and not a
  # transcription of it: window k starts k * REBAL_DAYS days after the first,
  # the first runs HOLD_DAYS days, so the two still share a day exactly while
  # k * REBAL_DAYS < HOLD_DAYS. At the shipped 63/21 that counts 2.
  overlapping_successors <- function(hold, rebal) sum(seq_len(hold) * rebal < hold)
  expect_equal(OVERLAP_LAG, overlapping_successors(HOLD_DAYS, REBAL_DAYS))
  # And it has to be small enough to estimate from the rebalance count.
  expect_lt(OVERLAP_LAG, 10L)
  # The max(1L, ...) clamp in the definition is inert at 63/21 -- the geometry
  # is 2 and the clamp returns 2 -- which is why the tautology this replaces
  # (expect_gte(OVERLAP_LAG, 1L), true by construction of that very clamp)
  # never failed and never could. The clamp is NOT inert where the windows do
  # not overlap: evaluated this session, hold 21 / rebal 21, hold 10 / rebal 21
  # and hold 63 / rebal 63 all give geometry 0 against a clamped 1. Lag 0 is
  # representable and means exactly "no correction" -- nw_vif sums its Bartlett
  # kernel over an empty lag set at q = 0 and returns 1 on any series with
  # variance, which is the assertion below. So for a non-overlapping
  # configuration the clamp would publish a Newey-West deflation the geometry
  # does not justify, while the note beside OVERLAP_LAG calls the lag a
  # structural fact. That is a defect in R/05_backtest.R, not in this test, and
  # outside this file's scope; it is recorded here rather than pinned, so
  # removing the clamp will not fail this block.
  expect_equal(nw_vif(c(1, 2, 3, 2, 1, 0, 1, 2, 3, 2, 1, 0), 0), 1)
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

  # The floor at 1 makes the correction one-directional. The Bartlett estimate
  # is not bounded below by 1 -- negative sample autocovariance at the lag puts
  # it under 1, which happens in a clear majority of iid draws at the length
  # this pipeline works with, and an unfloored estimate would then MAGNIFY the
  # very t the `significant` flags are taken on. Drawn across the series
  # lengths the pipeline can actually produce.
  set.seed(31)
  rs <- lapply(sample(4:40, 400, replace = TRUE),
               function(n) overlap_t(rnorm(n, mean = 0.05)))
  vifs <- vapply(rs, function(r) r$vif, numeric(1))
  # Finiteness first: min() of an all-NA vector is NA and -Inf once na.rm is on,
  # either of which would clear a lower bound without testing anything.
  expect_true(all(is.finite(vifs)))
  expect_gte(min(vifs), 1)
  expect_true(all(vapply(rs, function(r) abs(r$t_nw) <= abs(r$t) + 1e-12, logical(1))))
  # And the floor is not vacuous on this sample: it binds on some of the draws,
  # so the assertions above are testing the clamp rather than agreeing with an
  # estimate that happened to stay above 1 by itself.
  expect_gt(sum(abs(vifs - 1) < 1e-12), 0L)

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

test_that("the significance flags are taken on the corrected statistic and nothing else", {
  # No package skip: the subject here is the text of 05_backtest.R, which needs
  # none of the optional packages, and the file being absent is a failure.
  src <- paste(readLines(repo_path("R", "05_backtest.R"), warn = FALSE), collapse = "\n")
  # The flag drives an unqualified claim on the page, so it must not be taken
  # on the uncorrected figure. Pinned as source text because reproducing the
  # whole walk-forward loop here would take minutes and test the loop, not this.
  #
  # And it must not COALESCE to the uncorrected figure either. The correction
  # only shrinks a statistic now that the inflation is floored at 1, so the raw
  # t is always the larger of the two, and falling back to it set the flag on
  # the larger one exactly when the correction was unestimable -- the one
  # direction that manufactures significance rather than withholding it.
  expect_match(src, "significant = !is.na(t_stat_nw) & abs(t_stat_nw) > 2", fixed = TRUE)
  expect_false(grepl("coalesce(t_stat_nw, t_stat)", src, fixed = TRUE))
  expect_false(grepl("significant = !is.na(t_stat) & abs(t_stat) > 2", src, fixed = TRUE))
  # The reversal path keeps its Bonferroni bar, compares the corrected t, and
  # has the same no-fallback rule.
  expect_match(src, "significant = !is.na(ic_t_nw) & abs(ic_t_nw) > REVERSAL_T_BAR",
               fixed = TRUE)
  expect_false(grepl("coalesce(ic_t_nw, ic_t)", src, fixed = TRUE))
  expect_false(grepl("significant = !is.na(ic_t) & abs(ic_t) > REVERSAL_T_BAR", src, fixed = TRUE))
  # Both nightly loops print the statistic the flag was taken on, labelled.
  # Printing the raw t beside a flag computed from the corrected one is how a
  # reader ends up reconciling a number with a verdict that did not use it.
  expect_match(src, "t_nw {sprintf('%6.2f', r$t_stat_nw)}", fixed = TRUE)
  expect_match(src, "t_nw {sprintf('%5.2f', r$ic_t_nw)}", fixed = TRUE)
  expect_false(grepl("t {sprintf('%6.2f', r$t_stat)}  ", src, fixed = TRUE))
  expect_false(grepl("(t {sprintf('%5.2f', r$ic_t)})", src, fixed = TRUE))
})

# ── the app's fallback, all three arms ─────────────────────────────────────
#
# A book written before the correction existed carries neither new column, so
# the app falls back to the uncorrected t and says so. That branch would
# otherwise be dead code nobody ever ran -- which is how a page ends up quoting
# a number nobody computed. Rather than grep for it, the derivation block is
# lifted out of app.R and evaluated against all three shapes of input.
# What that covers, measured this session rather than claimed: the extracted
# block is 8 lines and 5 top-level expressions, every line of it runs in every
# arm, and both branches of num_or_na's finiteness test are taken -- the
# numeric branch in arms 1 and 2, the NA_real_ branch in arm 3.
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

test_that("the app's verdict statistic is derived from app.R's own code, all three arms", {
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

  # Arm 1: the 2026-11-17 book, the one that made the page assert a result it
  # did not have -- raw 2.5876, corrected 1.78. Not the currently shipped book:
  # that one's ic_t_stat is 0.94321395078990278 and it carries no corrected
  # column at all, which is the shape arm 2 covers. The verdict takes the
  # corrected figure.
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
  # Arms 1 and 2 together ARE the claim that the correction changes a verdict:
  # the same raw figure, routed through app.R's own derivation, lands above the
  # bar when the corrected column is missing and below it when it is present.
  # Both sides come out of the extracted block, so breaking either fails here.
  # This replaces expect_gt(abs(2.5876), 2) -- two constants typed into the
  # test, which exercised no repository code and could not fail.
  expect_gt(abs(old$used), 2)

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

# ── what the producers actually wrote ──────────────────────────────────────
#
# Everything above holds overlap_t to being arithmetically right and the app to
# handling both shapes of book. None of it reads a shipped book, so a pipeline
# that wrote the RAW statistic under the corrected column name would stay
# green: the app decides whether to apply the correction, and which caveat to
# print, purely from ic_t_stat_nw being present and finite, so that write would
# switch the correction off while the page said it was applied.
#
# A book that predates the correction is a legitimate shape -- it is the arm 2
# the app exists to handle, and as measured this session the shipped books are
# exactly that shape: data/backtest_headline.csv carries ic_t_stat
# 0.94321395078990278 and none of ic_t_stat_nw / ic_nw_vif / ic_overlap_lag, and
# the component and reversal books likewise carry none of theirs. So absence
# cannot be a failure here. It is not a skip either, which would be the whole
# check vanishing on the shape it is most likely to meet. Absence is instead
# asserted to be TOTAL: a partial write -- the corrected t without the VIF that
# scaled it -- fails on either branch, so neither branch is vacuous.
test_that("the shipped books publish the corrected columns whole, and they reconcile", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("overlap_t") && exists("OVERLAP_LAG"), "05_backtest.R not sourced")

  whole <- function(nm, cols, label) {
    hit <- cols[cols %in% nm]
    expect_true(length(hit) %in% c(0L, length(cols)),
                label = paste0(label, " corrected columns all-or-none (present: ",
                               if (length(hit)) paste(hit, collapse = ", ") else "none", ")"))
    length(hit) == length(cols)
  }

  # The books are the subject under test, not a dependency, so a missing one
  # fails. Only the optional packages above justify a skip in this block.
  ph  <- repo_path("data", "backtest_headline.csv")
  pic <- repo_path("data", "backtest_ic.csv")
  pc  <- repo_path("data", "backtest_components.csv")
  pr  <- repo_path("data", "reversal_results.csv")
  for (p in c(ph, pic, pc, pr)) expect_true(file.exists(p), label = basename(p))
  if (!all(file.exists(c(ph, pic, pc, pr)))) return(invisible(NULL))

  # ---- headline -----------------------------------------------------------
  hl <- read_csv(ph,  show_col_types = FALSE)
  ic <- read_csv(pic, show_col_types = FALSE)
  expect_equal(nrow(hl), 1L)
  expect_equal(nrow(ic), hl$rebalances[1])
  # Provenance of the figure the correction is applied to: the published raw t
  # has to be the iid t of the IC series shipped beside it, or the corrected
  # column cannot be checked against anything. On the 2026-11-30 book, measured
  # this session, overlap_t gives 0.94321395078990289 against a published
  # 0.94321395078990278 -- a relative difference of 1.2e-16.
  o <- overlap_t(ic$rank_ic)
  expect_true(is.finite(hl$ic_t_stat[1]))
  expect_equal(o$t, hl$ic_t_stat[1], tolerance = 1e-9)

  if (whole(names(hl), c("ic_t_stat_nw", "ic_nw_vif", "ic_overlap_lag"), "headline")) {
    expect_equal(hl$ic_overlap_lag[1], OVERLAP_LAG)
    # Not the raw figure under a corrected name: the same series, through the
    # repository's own function, to 1e-9.
    expect_equal(hl$ic_nw_vif[1],    o$vif,  tolerance = 1e-9)
    expect_equal(hl$ic_t_stat_nw[1], o$t_nw, tolerance = 1e-9)
    # overlap_t's contract, which is what makes the substitution visible in the
    # file: an estimable VIF gives a corrected t, an inestimable one gives NA.
    est <- is.finite(hl$ic_nw_vif[1]) && hl$ic_nw_vif[1] > 0
    expect_equal(is.na(hl$ic_t_stat_nw[1]), !est)
    # And the identity the page's caveat quotes: corrected = raw / sqrt(VIF).
    if (est) expect_equal(hl$ic_t_stat_nw[1],
                          hl$ic_t_stat[1] / sqrt(hl$ic_nw_vif[1]), tolerance = 1e-9)
  }

  # ---- components ---------------------------------------------------------
  cp <- read_csv(pc, show_col_types = FALSE)
  expect_gt(nrow(cp), 0L)
  # The raw t is recomputable from the row the producer wrote, and must be:
  # measured this session, all six rows agree to 3.9e-16.
  fin <- is.finite(cp$t_stat) & is.finite(cp$ic_sd) & cp$ic_sd > 0
  expect_true(any(fin))
  expect_equal(cp$t_stat[fin],
               (cp$mean_ic / (cp$ic_sd / sqrt(cp$rebalances)))[fin], tolerance = 1e-9)
  if (whole(names(cp), c("t_stat_nw", "nw_vif"), "components")) {
    est <- is.finite(cp$nw_vif) & cp$nw_vif > 0
    # Compared as a pattern over every row, so this cannot pass by being empty.
    expect_equal(is.na(cp$t_stat_nw), !est)
    expect_equal(cp$t_stat_nw[est], (cp$t_stat / sqrt(cp$nw_vif))[est], tolerance = 1e-9)
  }

  # ---- reversal -----------------------------------------------------------
  rv <- read_csv(pr, show_col_types = FALSE)
  expect_gt(nrow(rv), 0L)
  if (whole(names(rv), c("ic_t_nw", "ic_nw_vif", "ls_t_nw"), "reversal")) {
    est <- is.finite(rv$ic_nw_vif) & rv$ic_nw_vif > 0
    expect_equal(is.na(rv$ic_t_nw), !est)
    expect_equal(rv$ic_t_nw[est], (rv$ic_t / sqrt(rv$ic_nw_vif))[est], tolerance = 1e-9)
    # ls_t_nw has no VIF of its own published, so the most this book holds it to
    # is estimability: the long-short series has the same length as the IC
    # series on its row, so where the IC VIF was estimable and ls_t is a number
    # the correction cannot be missing.
    expect_false(any(est & is.finite(rv$ls_t) & is.na(rv$ls_t_nw)))
  }
})

# One invariant over every path that corrects a t-statistic, asserted on the
# CODE rather than on the shipped book.
#
# Both instances of the same bug shipped because each path was checked on its
# own arithmetic and nothing checked the property they all claim. A correction
# that can make a statistic LARGER is not a correction, and the page says so
# explicitly -- it calls the uncorrected figure "an upper bound on the true
# significance" in three places. Shipped on 2026-12-02, at the same time:
#
#   component "Positive-alpha streak"  nw_vif 0.7335  t 1.011 -> t_nw 1.180
#   equity    excess_t_nw              vif    0.6892  t 2.002 -> t_nw 2.411
#
# The second crossed t_crit_95 = 2.3646 at 7 degrees of freedom, so the
# inflation turned a statistic that does not clear the 95% bar into one that
# does.
#
# Deliberately NOT a check over data/*.csv. Unit tests run BEFORE the pipeline
# in the nightly, so a bound on a published figure is read from the PREVIOUS
# night's file: the first run after this fix would fail on a book the fix had
# not yet regenerated, and it would keep failing until a human edited the test.
# The published-output form of this invariant lives in tools/verify_pipeline.R,
# which runs after the pipeline and therefore reads what this code just wrote.
test_that("overlap_t can never enlarge the statistic it corrects", {
  skip_if_not(pkgs_ok, pkgs_why)
  # Absence of the subject is a failure, as in the first block of this file.
  expect_true(exists("overlap_t"))
  expect_true(exists("nw_vif"))
  if (!exists("overlap_t") || !exists("nw_vif")) return(invisible(NULL))
  ot <- overlap_t; nv <- nw_vif

  # A series built to make the Bartlett ratio come out BELOW 1: alternating
  # signs give negative autocorrelation at lag 1, which is the regime that
  # produced both shipped defects.
  alt <- rep(c(1, -1), 20) + c(0.01, -0.02)
  v_alt <- nv(alt, 2L)
  expect_true(is.finite(v_alt))
  expect_lt(v_alt, 1)                       # the regime really is reachable
  r <- ot(alt, 2L)
  expect_equal(r$vif, 1)                    # floored where it is applied
  expect_equal(abs(r$t_nw), abs(r$t))       # so the statistic is left alone

  # And over many shapes: iid, strongly autocorrelated, and alternating. The
  # loop ACCUMULATES and asserts once -- 4000 assertions inside it would make
  # the suite total say nothing about how much this file covers.
  set.seed(7)
  worst_ratio <- 0; worst_identity <- 0; below <- 0L; seen <- 0L
  for (k in seq_len(4000)) {
    n <- sample(4:40, 1)
    x <- switch(sample(3, 1),
                stats::rnorm(n),
                as.numeric(stats::filter(stats::rnorm(n), 0.7, method = "recursive")),
                rep(c(1, -1), length.out = n) + stats::rnorm(n, sd = 0.1))
    o <- ot(x, 2L)
    if (!is.finite(o$t) || !is.finite(o$t_nw)) next
    seen <- seen + 1L
    vh <- nv(x, 2L)
    if (!is.na(vh) && vh < 1) below <- below + 1L
    worst_ratio <- max(worst_ratio, abs(o$t_nw) / max(abs(o$t), 1e-12))
    # The published vif must be the divisor that was actually used: the page
    # quotes it inside "divides it by the square root of a %.2fx variance
    # inflation", and that sentence has to be true of the figure beside it.
    worst_identity <- max(worst_identity,
                          abs(abs(o$t) / sqrt(o$vif) - abs(o$t_nw)))
  }
  expect_gt(seen, 1000L)                 # the draws were not all degenerate
  expect_lte(worst_ratio, 1 + 1e-9)
  expect_lt(worst_identity, 1e-10)
  # If no draw landed below 1 the loop proved nothing about the floor.
  expect_gt(below, 0L)
})

test_that("the equity path floors its divisor too, at both assignments", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(exists("nw_vif"), "05_backtest.R not sourced")

  # This block used to grep the source for the literal `sqrt(max(`. That
  # pinned the TOKEN and not the floor: rewriting `sqrt(max(v, 1))` as
  # `sqrt(max(v))` -- a one-argument max(), which is the identity and removes
  # the floor completely -- satisfied the grep and passed all 94 assertions in
  # this file while reintroducing the exact magnification the floor exists to
  # prevent. Mutation-confirmed 2026-12-03. A source match is a proxy for
  # behaviour; this now EXECUTES the two assignments instead.
  src  <- readLines(repo_path("R", "05_backtest.R"), warn = FALSE)
  code <- sub("#.*$", "", src)

  # Lift a brace-delimited region starting at the line `at`, by counting
  # braces. Comments are stripped above and neither block contains a brace
  # inside a string, so counting is sound here.
  to_close <- function(at) {
    depth <- 0L
    for (k in at:length(code)) {
      depth <- depth + lengths(regmatches(code[k], gregexpr("\\{", code[k]))) -
                        lengths(regmatches(code[k], gregexpr("\\}", code[k])))
      if (k > at || depth == 0L) if (depth <= 0L) return(k)
    }
    NA_integer_
  }
  one <- function(re, what) {
    at <- grep(re, code)
    # An anchor that stops matching must FAIL here. Falling through to a
    # partial lift would test a fragment and report success.
    expect_length(at, 1L)
    if (length(at) != 1L) stop("anchor did not match exactly once: ", what)
    at
  }

  a_edge <- one("^\\s*m\\$edge_vs_univ_t_nw\\s*<-\\s*\\{\\s*$", "edge_vs_univ_t_nw")
  a_exc  <- one("^\\s*m\\$excess_t_nw\\s*<-\\s*\\{\\s*$",      "excess_t_nw")
  a_dt   <- one("^\\s*daily_t <- function\\(x\\) \\{\\s*$",       "daily_t")
  end    <- to_close(a_exc)
  expect_true(!is.na(end) && end > a_exc)
  # The lifted region must span both assignments and the two measurement
  # columns that sit between them.
  region <- paste(code[a_edge:end], collapse = "\n")
  for (nm in c("m$edge_vs_univ_t_nw", "m$nw_vif_vs_univ",
               "m$nw_vif_vs_spy", "m$excess_t_nw"))
    expect_true(grepl(nm, region, fixed = TRUE), info = nm)

  dt_src <- paste(code[a_dt:to_close(a_dt)], collapse = "\n")

  # Execute the real lines against a supplied frame. The t-statistic helper is
  # lifted from the same file rather than re-implemented, so the test cannot
  # pass by agreeing with its own copy of the arithmetic.
  run_eq <- function(spread, ex_u, vif_u) {
    e <- new.env(parent = globalenv())
    eval(parse(text = dt_src), envir = e)
    e$nw_vif <- nw_vif
    e$curve  <- data.frame(model_ret = spread, spy_ret = 0)
    e$ex_u   <- ex_u
    e$vif_u  <- vif_u
    e$edge_beta_adj <- 0
    e$m <- list()
    eval(parse(text = region), envir = e)
    c(e$m, list(daily_t = e$daily_t))
  }

  set.seed(3)
  # Strong negative autocorrelation at the lag drives the Bartlett estimate
  # below 1. Unfloored, 0.0144 would multiply the statistic by 8.3x.
  alt  <- rep(c(1, -1), 60) + rnorm(120, 0, 0.05) + 0.08
  # Persistent series: a genuine inflation above 1, so the floor must NOT bind.
  pers <- as.numeric(stats::filter(rnorm(400), 0.8, "recursive")) + 0.3

  # ---- the floor binds: measured below 1, nothing is magnified ----
  lo  <- run_eq(alt, alt, nw_vif(alt))
  raw <- lo$daily_t(alt)
  meas <- nw_vif(alt)
  expect_lt(meas, 1)
  # Divided by sqrt(1), so the corrected figure IS the raw figure.
  expect_equal(lo$excess_t_nw,       raw, tolerance = 1e-12)
  expect_equal(lo$edge_vs_univ_t_nw, raw, tolerance = 1e-12)
  # And it is emphatically NOT what the unfloored divisor would have produced.
  expect_gt(abs(raw / sqrt(meas)), 2 * abs(raw))
  expect_lt(abs(lo$excess_t_nw), 0.5 * abs(raw / sqrt(meas)))
  # The MEASUREMENT stays unfloored in both published columns: a ratio below 1
  # is a real finding about the series and rounding it up would erase it.
  expect_equal(lo$nw_vif_vs_spy,  meas, tolerance = 1e-12)
  expect_equal(lo$nw_vif_vs_univ, meas, tolerance = 1e-12)
  expect_lt(lo$nw_vif_vs_spy,  1)
  expect_lt(lo$nw_vif_vs_univ, 1)

  # ---- the floor does not bind: a real correction is applied ----
  hi    <- run_eq(pers, pers, nw_vif(pers))
  raw_h <- hi$daily_t(pers)
  meas_h <- nw_vif(pers)
  expect_gt(meas_h, 1)
  expect_equal(hi$excess_t_nw,       raw_h / sqrt(meas_h), tolerance = 1e-12)
  expect_equal(hi$edge_vs_univ_t_nw, raw_h / sqrt(meas_h), tolerance = 1e-12)
  # Strictly shrunk. This is what fails if the division is dropped altogether,
  # which the equality above would otherwise tolerate at vif == 1.
  expect_lt(abs(hi$excess_t_nw), abs(raw_h))

  # ---- an unestimable ratio stays NA rather than becoming 1 ----
  na <- run_eq(pers, pers, NA_real_)
  expect_true(is.na(na$edge_vs_univ_t_nw))
})
