# Three claims on the Methodology page, each gated on a predicate that is not
# the one it talks about.
#
# 1. "Two hypotheses tested, both rejected on the evidence" sat inside the
#    reversal table's `else` arm, gated on `any(bt_reversal$significant)`
#    alone. It says BOTH legs. Over the last 40 shipped headline books the
#    momentum channel was affirmative on 16 of them while the reversal column
#    was all-FALSE, so on 40% of them the page carried "mean rank IC of +0.062
#    with t = 2.35 clears the conventional |t| > 2 bar" and "both rejected on
#    the evidence" a few hundred pixels apart. Four of those books are replayed
#    below.
#
# 2. The overlap caveat stated an effective sample size of
#    round(rebalances / (overlap_lag + 1)) = 9 and, in the same sentence, a
#    measured variance inflation of 1.70x. Those are two different claims about
#    one quantity: n / VIF is an identity -- Newey-West gives
#    var(mean) = (sd^2/n) * VIF, so the corrected t IS the iid t at n / VIF --
#    while n / (lag + 1) assumes every overlapping window is perfectly
#    correlated, making it a floor rather than an estimate. They disagreed by
#    1.77x.
#
# 3. The reversal table's "t" column, its pick of the extreme window and the
#    sentence quoting it all read the raw `ic_t`, after the backtest moved
#    `significant` and `effect` onto coalesce(ic_t_nw, ic_t). So the page stated
#    the bar with one statistic and tested it with another.
#
# These tests RENDER app.R's own blocks against constructed books rather than
# grepping them, because the defect in every case was prose that was present
# and wrong rather than absent. Absence of a block is a FAILURE here, never a
# skip: written the other way round, reverting app.R turned the whole file into
# silent skips.

pkgs_ok  <- have_pkgs("shiny")
pkgs_why <- missing_pkgs("shiny")
app_file <- repo_path("app", "app.R")

app_lines <- function() readLines(app_file, warn = FALSE)

# Wrapped in braces: a top-level `if (...)` whose `else` begins the next line
# is a parse error, so a lifted fragment must be braced before it is evaluated.
braced <- function(lines) paste(c("{", lines, "}"), collapse = "\n")

# The momentum verdict and the overlap caveat: from num_or_na through the end
# of overlap_note.
ic_block <- function(txt) {
  a <- grep("^      num_or_na <- function\\(x\\) \\{", txt)
  b <- grep('^                                        "root of a %\\.2fx variance inflation"\\), ic_vif\\)\\)\\)', txt)
  if (length(a) != 1 || length(b) != 1 || b <= a) return(NULL)
  braced(txt[a:b])
}

# The whole reversal section, ending at the "}," before the Data sources
# heading. Brace counting cannot find that close: the block contains braces
# inside string literals and comments.
rev_block <- function(txt) {
  a <- grep("^      if \\(!is\\.null\\(bt_reversal\\) && nrow\\(bt_reversal\\) > 0\\) \\{", txt)
  m <- grep('^      tags\\$h2\\("Data sources"\\),', txt)
  if (length(a) != 1 || length(m) != 1 || m <= a) return(NULL)
  closes <- grep("^      \\},\\s*$", txt[a:(m - 1)])
  if (!length(closes)) return(NULL)
  sub(",\\s*$", "", paste(txt[a:(max(closes) + a - 1)], collapse = "\n"))
}

# The lifted blocks call tags/tagList/div. have_pkgs() checks that shiny is
# installed; it does not attach it, so an env parented on globalenv() cannot
# resolve them. Parenting on the namespace reaches shiny's exports without
# putting anything on the search path for the rest of the suite.
shiny_env <- function() new.env(parent = asNamespace("shiny"))

plain <- function(tag) {
  t <- paste(as.character(tag), collapse = " ")
  t <- gsub("<[^>]*>", " ", t)
  t <- gsub("&[a-z]+;|&#[0-9]+;", "", t)
  gsub("[ \t\n]+", " ", t)
}

HEAD <- data.frame(hold_days = 63L, rebalances = 28L)
COMP <- data.frame(
  label = c("Annualised alpha", "Information ratio", "Blended score (baseline)",
            "Alpha, trailing 63d", "Positive-alpha streak", "Hit rate vs SPY"),
  mean_ic = c(0.0295, 0.0292, 0.0274, 0.0185, 0.0118, 0.0036),
  t_stat  = c(0.96, 0.98, 0.94, 0.55, 0.46, 0.17),
  pct_positive = c(.50, .57, .50, .54, .61, .46),
  significant = FALSE, stringsAsFactors = FALSE)
REV <- data.frame(
  formation_days = c(5L, 10L, 21L, 63L),
  mean_ic = c(-0.0164, -0.0005, 0.0281, 0.0200),
  ic_t    = c(-0.721, -0.019, 1.046, 0.660),
  ls_spread_ann = c(0.0352, -0.0308, -0.1644, -0.1942),
  significant = FALSE, effect = "none", stringsAsFactors = FALSE)

run_ic <- function(blk, h) {
  e <- shiny_env(); assign("h", h, envir = e)
  eval(parse(text = blk), envir = e)
  list(sig = get("mom_ic_sig", envir = e), neff = get("ic_neff", envir = e),
       used = get("ic_t_used", envir = e), corr = get("ic_corr", envir = e),
       note = plain(get("overlap_note", envir = e)))
}

run_rev <- function(blk, rev = REV, head = HEAD, mom_ic = FALSE, mom_comp = FALSE,
                    comp = COMP) {
  e <- shiny_env()
  assign("bt_reversal", rev, e); assign("bt_headline", head, e)
  assign("bt_components", comp, e)
  assign("mom_ic_sig", mom_ic, e); assign("mom_comp_sig", mom_comp, e)
  plain(eval(parse(text = blk), envir = e))
}

test_that("the effective sample size is the one the correction actually used", {
  skip_if_not(pkgs_ok, pkgs_why)
  blk <- ic_block(app_lines())
  expect_false(is.null(blk), label = "app.R derives an effective sample size")
  if (is.null(blk)) return(invisible(NULL))

  # The identity, on the figures the pipeline publishes for the shipped IC
  # series: VIF 1.6997 over 28 rebalances, raw t 0.9432, corrected 0.7235.
  v <- 1.6997; n <- 28L; t_raw <- 0.9432
  r <- run_ic(blk, data.frame(ic_t_stat = t_raw, ic_t_stat_nw = t_raw / sqrt(v),
                              ic_nw_vif = v, ic_overlap_lag = 2L,
                              rebalances = n, hold_days = 63L))
  # n / VIF, not n / (lag + 1). Those were 16.47 and 9 on this book.
  expect_equal(r$neff, n / v)
  expect_match(r$note, "roughly 16 independent observations, not 28", fixed = TRUE)
  expect_false(grepl("roughly 9 independent", r$note, fixed = TRUE))
  # And the identity itself: the corrected t IS the iid t at that sample size,
  # which is what makes n / VIF the right quantity rather than a nicer-looking
  # one. If this fails, the sentence is describing a correction nobody applied.
  expect_equal(t_raw / sqrt(v), t_raw / sqrt(n / r$neff), tolerance = 1e-12)

  # Nothing may reach the page as "NA". The %.2fx multiplier printed
  # "a NAx variance inflation" for a book carrying a corrected t with no VIF.
  na_vif <- run_ic(blk, data.frame(ic_t_stat = t_raw, ic_t_stat_nw = 0.72,
                                   ic_nw_vif = NA_real_, ic_overlap_lag = 2L,
                                   rebalances = n, hold_days = 63L))
  expect_true(na_vif$corr)
  expect_false(grepl("NA", na_vif$note))
  expect_match(na_vif$note, "corrects for that overlap", fixed = TRUE)

  # A zero or negative VIF is not a correction either, and must not divide.
  for (bad in c(0, -1)) {
    z <- run_ic(blk, data.frame(ic_t_stat = t_raw, ic_t_stat_nw = 0.72,
                                ic_nw_vif = bad, ic_overlap_lag = 2L,
                                rebalances = n, hold_days = 63L))
    expect_true(is.na(z$neff))
    expect_false(grepl("NA|Inf", z$note))
  }
})

test_that("the momentum bar is written once and applied where the verdict is taken", {
  skip_if_not(pkgs_ok, pkgs_why)
  txt <- app_lines()
  blk <- ic_block(txt)
  expect_false(is.null(blk))
  if (is.null(blk)) return(invisible(NULL))

  # The threshold exists in exactly one place. Two copies drifting apart is how
  # the closing paragraph came to contradict the callout above it.
  expect_length(grep("^      honest <- if \\(!mom_ic_sig\\)", txt), 1L)
  expect_length(grep("^      mom_ic_sig <- ", txt), 1L)

  mk <- function(t_stat, t_nw = NULL) {
    h <- data.frame(ic_t_stat = t_stat, ic_nw_vif = 1.7, ic_overlap_lag = 2L,
                    rebalances = 28L, hold_days = 63L)
    if (!is.null(t_nw)) h$ic_t_stat_nw <- t_nw
    run_ic(blk, h)$sig
  }
  # Both sides of the bar, and the boundary itself. 2.0 exactly is significant:
  # the branch is `< 2` on the honest side, so the bar must be `>= 2` here or
  # one input falls through both arms.
  expect_false(mk(1.99)); expect_true(mk(2.00)); expect_true(mk(2.01))
  expect_false(mk(-1.99)); expect_true(mk(-2.00))
  # NA is not significance.
  expect_false(mk(NA_real_))
  # And the bar is applied to the CORRECTED statistic when there is one.
  expect_false(mk(2.5876, 1.78))
  expect_true(mk(2.5876))
})

test_that("the closing paragraph claims both legs only when both were rejected", {
  skip_if_not(pkgs_ok, pkgs_why)
  blk <- rev_block(app_lines())
  expect_false(is.null(blk), label = "app.R renders a reversal verdict")
  if (is.null(blk)) return(invisible(NULL))

  BOTH <- "Two hypotheses tested, both rejected on the evidence"
  ONE  <- "Reversal is rejected on the evidence"

  # Neither momentum channel affirmative: the original sentence, unchanged.
  t <- run_rev(blk, mom_ic = FALSE, mom_comp = FALSE)
  expect_match(t, BOTH, fixed = TRUE)
  expect_false(grepl(ONE, t, fixed = TRUE))

  # Either channel affirmative: it must not claim momentum was rejected.
  for (cfg in list(c(TRUE, FALSE), c(FALSE, TRUE), c(TRUE, TRUE))) {
    t <- run_rev(blk, mom_ic = cfg[1], mom_comp = cfg[2])
    expect_false(grepl(BOTH, t, fixed = TRUE),
                 label = sprintf("ic_sig=%s comp_sig=%s claims both rejected",
                                 cfg[1], cfg[2]))
    expect_match(t, ONE, fixed = TRUE)
    # It defers upward rather than restating a significance the callouts above
    # it qualify.
    expect_match(t, "momentum leg is not rejected", fixed = TRUE)
  }
})

test_that("the four books that shipped the contradiction would now suppress it", {
  skip_if_not(pkgs_ok, pkgs_why)
  skip_if_not(nzchar(Sys.which("git")), "git not on PATH")
  blk <- ic_block(app_lines())
  expect_false(is.null(blk))
  if (is.null(blk)) return(invisible(NULL))

  # Real shipped books, read out of this repository's own history. Four carried
  # a headline t over 2 with an all-FALSE reversal column, which is exactly the
  # state in which the old gate rendered "both rejected". 53b02b7 is the
  # control: 1.899, below the bar, where the sentence was correct and must
  # still render.
  want <- c(eebc6a2 = TRUE, b89af18 = TRUE, "1fdbc22" = TRUE,
            "158df2a" = TRUE, "53b02b7" = FALSE)
  seen <- 0L
  for (sha in names(want)) {
    raw <- suppressWarnings(system2("git", c("-C", shQuote(repo_root), "show",
                                            paste0(sha, ":app/backtest_headline.csv")),
                                    stdout = TRUE, stderr = FALSE))
    if (!length(raw) || !is.null(attr(raw, "status"))) next
    h <- tryCatch(utils::read.csv(text = paste(raw, collapse = "\n"))[1, ],
                  error = function(e) NULL)
    if (is.null(h) || !"ic_t_stat" %in% names(h)) next
    seen <- seen + 1L
    expect_equal(run_ic(blk, h)$sig, want[[sha]],
                 label = sprintf("%s (ic_t_stat = %.3f) momentum affirmative",
                                 sha, h$ic_t_stat))
  }
  # A shallow clone or a rewritten history would make every lookup fail, and
  # the loop would then pass with nothing checked.
  expect_gt(seen, 0L)
})

test_that("the reversal verdict carries its caveats on both sides", {
  skip_if_not(pkgs_ok, pkgs_why)
  blk <- rev_block(app_lines())
  expect_false(is.null(blk))
  if (is.null(blk)) return(invisible(NULL))

  MULTI <- "4 chances at a false positive"
  sig <- REV; sig$significant <- c(FALSE, FALSE, FALSE, TRUE)
  sig$ic_t[4] <- 2.71; sig$effect[4] <- "momentum"

  # The affirmative branch was one unqualified sentence while the other side
  # carried the multiple-comparisons bar and the correlated-signs warning.
  aff <- run_rev(blk, rev = sig)
  expect_match(aff, "A window clears the adjusted significance bar", fixed = TRUE)
  expect_match(aff, MULTI, fixed = TRUE)
  # It also quotes the window and the bar rather than asserting the result.
  expect_match(aff, "63-day formation window reaches t = +2.71", fixed = TRUE)
  expect_match(aff, "past the 2.5 bar", fixed = TRUE)
  expect_match(aff, "one window of 4", fixed = TRUE)
  expect_false(grepl("Two hypotheses tested", aff, fixed = TRUE))

  expect_match(run_rev(blk), MULTI, fixed = TRUE)

  # The correlated-signs note tracks the table's row count. It said "four
  # independent confirmations" against a table of nrow(bt_reversal) rows.
  neg <- REV; neg$mean_ic <- c(-0.0164, -0.0005, -0.0281, -0.0200)
  expect_match(run_rev(blk, rev = neg), "4 independent confirmations", fixed = TRUE)
  t3 <- run_rev(blk, rev = neg[1:3, ])
  expect_match(t3, "3 independent confirmations", fixed = TRUE)
  expect_false(grepl("4 independent confirmations", t3, fixed = TRUE))
  # And it renders only when every window really is negative.
  expect_false(grepl("independent confirmations", run_rev(blk), fixed = TRUE))
})

test_that("the reversal prose quotes the statistic its own flag was taken on", {
  skip_if_not(pkgs_ok, pkgs_why)
  blk <- rev_block(app_lines())
  expect_false(is.null(blk))
  if (is.null(blk)) return(invisible(NULL))

  # With the corrected column: the table pairs the two figures, the extreme is
  # picked on the corrected one, and the note says which it is describing.
  rc <- REV; rc$ic_t_nw <- c(-0.55, -0.014, 0.80, 0.50)
  t <- run_rev(blk, rev = rc)
  expect_match(t, "0.80 (1.05)", fixed = TRUE)
  expect_match(t, "t (raw)", fixed = TRUE)
  expect_match(t, "window at t = +0.80", fixed = TRUE)
  expect_match(t, "overlap-corrected t-statistic", fixed = TRUE)
  expect_false(grepl("predates the published correction", t, fixed = TRUE))

  # Without it: the raw figure, and the prose says the bar is an upper bound
  # rather than claiming a correction the file does not carry.
  t0 <- run_rev(blk)
  expect_match(t0, "window at t = +1.05", fixed = TRUE)
  expect_match(t0, "predates the published correction", fixed = TRUE)
  expect_false(grepl("t (raw)", t0, fixed = TRUE))

  # Present but all-NA, which a partial run produces: behaves as absent.
  rn <- REV; rn$ic_t_nw <- NA_real_
  tn <- run_rev(blk, rev = rn)
  expect_match(tn, "window at t = +1.05", fixed = TRUE)
  expect_match(tn, "predates the published correction", fixed = TRUE)

  # Mixed: one row corrected, the rest not. run_reversal_test sets
  # `significant` from ic_t_nw alone and calls a row with no corrected figure
  # "undetermined" -- it deliberately does NOT coalesce to the raw value, because
  # the raw figure is the larger one and falling back to it leans toward
  # claiming significance precisely when the correction could not be estimated.
  # So the page must not substitute a raw figure into the corrected position.
  rm <- REV; rm$ic_t_nw <- c(NA, NA, NA, 2.40)
  tm <- run_rev(blk, rev = rm)
  expect_match(tm, "63-day window at t = +2.40", fixed = TRUE)
  # The three rows with no corrected figure say so. Their raw values are
  # +1.043/-0.721, +0.232/-0.019 and +1.011/+1.046 in this fixture; none may
  # appear where a corrected figure belongs.
  expect_match(tm, "n/a (-0.72)", fixed = TRUE)
  expect_match(tm, "n/a (-0.02)", fixed = TRUE)
  expect_match(tm, "n/a (1.05)", fixed = TRUE)
  # And the pick never lands on a row whose correction is missing, even when
  # that row carries the largest raw figure in the table.
  big <- REV; big$ic_t <- c(-0.72, -0.02, 1.05, 9.99)
  big$ic_t_nw <- c(1.80, NA, NA, NA)
  tb <- run_rev(blk, rev = big)
  expect_match(tb, "5-day window at t = +1.80", fixed = TRUE)
  expect_false(grepl("at t = +9.99", tb, fixed = TRUE))
})

test_that("the strongest-window adjective is derived, not asserted", {
  skip_if_not(pkgs_ok, pkgs_why)
  blk <- rev_block(app_lines())
  expect_false(is.null(blk))
  if (is.null(blk)) return(invisible(NULL))

  # "Nothing comes close" was hardcoded beside a figure read from the file, in
  # a sentence that also names 2.0 as the usual bar. A window between the two
  # bars therefore printed "nothing comes close" directly above its own 2.01.
  low <- REV
  expect_match(run_rev(blk, rev = low), "Nothing comes close;", fixed = TRUE)

  mid <- REV; mid$ic_t[4] <- 2.01
  t <- run_rev(blk, rev = mid)
  expect_false(grepl("Nothing comes close", t, fixed = TRUE))
  expect_match(t, "clears the conventional 2.0 bar but not the adjusted one", fixed = TRUE)
  expect_match(t, "63-day window at t = +2.01", fixed = TRUE)

  # At or above the adjusted bar but with the flag unset -- a book whose
  # `significant` column disagrees with its own t. Say so plainly rather than
  # printing either "nothing comes close" or an affirmative verdict.
  hi <- REV; hi$ic_t[4] <- 2.90
  th <- run_rev(blk, rev = hi)
  expect_false(grepl("Nothing comes close", th, fixed = TRUE))
  expect_match(th, "sits below the adjusted bar", fixed = TRUE)

  # Every t NA: which.max returns integer(0), which collapsed the sprintf to
  # character(0) and truncated the published sentence mid-phrase.
  na <- REV; na$ic_t <- NA_real_
  tna <- run_rev(blk, rev = na)
  expect_match(tna, "No window reports a usable t-statistic", fixed = TRUE)
  expect_false(grepl("the strongest is the", tna, fixed = TRUE))
})

test_that("the disclosure states the absence of a demonstration, not a result", {
  txt <- app_lines()
  at <- grep("Model output is not a recommendation", txt)
  expect_length(at, 1L)
  # To the end of this tags$p() call, not a fixed line count.
  endp <- grep('^             "not enough evidence to establish skill', txt)
  expect_length(endp, 1L)
  if (length(at) != 1 || length(endp) != 1 || endp < at) return(invisible(NULL))
  # Comments stripped FIRST. The replacement comment quotes the sentence it
  # removed, to record what was wrong with it, so matching over the raw lines
  # finds the old wording inside the explanation of why it went -- which is how
  # this assertion failed on a correct fix. Same reason test-data-integrity.R
  # and test-pipeline-provenance.R decomment before checking for a construct.
  blk <- paste(grep("^\\s*#", txt[at:endp], invert = TRUE, value = TRUE),
               collapse = " ")

  # It asserted "this model shows no statistically significant ability to
  # predict forward returns" and cross-referenced the verdict 350 lines above,
  # which branches at a hard |t| > 2. On 27 of 74 shipped books it branched the
  # other way. Deriving the sentence would be worse -- a legal disclosure that
  # talks itself up on a small-sample statistic -- so it now claims only what
  # is true on both sides of the bar.
  expect_false(grepl("no statistically significant ability", blk, fixed = TRUE))
  expect_false(grepl("As documented above", blk, fixed = TRUE))
  expect_match(blk, "No predictive skill has been demonstrated", fixed = TRUE)
  expect_match(blk, "whichever way its t-statistic falls", fixed = TRUE)
})
