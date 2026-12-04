# Verify the nightly pipeline output before anything is published.
#
# This is a FILE, not an Rscript -e argument, and that is the whole point.
#
# R caps an `Rscript -e` expression, but NOT at a count of the bytes you wrote.
# `$R_HOME/bin/R` is a shell script, and before R sees the argument it rewrites
# every space as `~+~`, every newline as `~n~` and every tab as `~t~` (lines
# 196-197). Each of those costs THREE bytes against the limit, so indented
# multi-line R measures about 1.5x its own size. Over the limit R prints
#     WARNING: '-e <encoded expression>'
# to STDOUT (not stderr), discards the expression, and falls through to reading
# a program from stdin. On a runner stdin is /dev/null, so it reads EOF, finds
# nothing to do, and EXITS 0. The step runs nothing and reports success.
#
# This program was inlined that way. It went silent at commit 6e17f66 on
# 2026-10-26 -- 9109 raw bytes, which any raw-byte threshold would have passed,
# but 13871 encoded. The first affected nightly is run #246 on 2026-10-27,
# whose verify step emitted the WARNING and nothing else; run #245 the night
# before had failed loudly with a bash syntax error. 6e17f66 is titled "An
# apostrophe in a comment was taking the nightly down": fixing the apostrophe
# converted a loud failure into a silent one, and nobody looked again.
#
# Seven nightly commits published with no verification at all: 10-27, 10-28,
# 10-29, 10-31, 11-01, 11-02 and 11-03. Not just the dark-feed gate -- the
# core-file checks, the run-stamp provenance check that 856380c was written to
# add, and the step-summary table all live here, so the Data health table was
# missing from every one of those runs. `steps.verify.outcome != 'failure'` on
# the commit gate was vacuous: a step that runs nothing cannot fail.
#
# Measured on R 4.5.2 by bisection: an argument of 9997 encoded bytes runs and
# 9998 is refused, and an all-space payload reaches that same ceiling at
# exactly one third of the raw bytes a whitespace-free one does -- which is how
# the encoding was confirmed rather than inferred. The limit is cumulative
# across all -e arguments in one invocation, not per argument. In this workflow
# the largest block known to have run is 8043 encoded (the verify step at
# 9d9bc94); the one R threw away was 13871. The ceiling belongs to the R build,
# so tools/lint_workflow_r.R refuses anything over 8000 rather than sitting
# near it.
#
# As a script file the same mistake is impossible. There is no length limit, a
# syntax error exits non-zero and names a line, and apostrophes are allowed --
# the no-apostrophe rule in tools/lint_workflow_r.R exists only because bash
# closes a single-quoted -e argument at the first apostrophe.
#
# Run from the repository root:  Rscript tools/verify_pipeline.R

suppressMessages(library(readr))
files <- c("data/master_scored.csv","data/top15_sweetspot.csv",
           "data/top15_unicorns.csv","data/alpha_history.csv",
           # The benchmark leg. The walk-forward re-estimates beta inside each
           # formation window and refuses to run without this file -- but that
           # refusal is a stop() inside a tryCatch in the nightly, which only
           # message()s, and the copy step ships data/ regardless. So the
           # absence of this file does not fail anything on its own; it just
           # silently leaves yesterday's backtest in place. Listing it here is
           # what makes it visible.
           "data/spy_history.csv",
           "data/price_history.csv",
           "data/market_news.csv","data/earnings_calendar.csv",
           "data/wsb_trending.csv","data/stocktwits_trending.csv",
           "data/macro_data.csv","data/sector_performance.csv",
           "data/stock_news.csv","data/sec_filings.csv",
           "data/sec_financials.csv","data/tv_channels.csv")
# Age is measured from the last commit that CHANGED the file, so a
# legitimately slow-moving file would otherwise trip STALE every day.
# Company financials only move when a 10-Q or 10-K lands.
max_age <- c("data/sec_financials.csv" = 24 * 120)
out <- c("## Data health", "",
         "| File | Rows | Age (h) | Status |", "|---|---:|---:|---|")
problems <- character(0)
# Split hard breakage from soft noise. Only the files every screen
# reads are fatal; news/sentiment/TV feeds fail for reasons outside
# this pipeline and must not halt the run. Staleness is deliberately
# NOT fatal: a weekend run produces identical data, nothing gets
# committed, and the last-commit age crosses the threshold by Monday
# through no fault of the pipeline.
CORE <- c("data/master_scored.csv", "data/top15_sweetspot.csv",
          "data/top15_unicorns.csv", "data/price_history.csv",
          "data/macro_data.csv")
# Not in CORE: the app runs without a backtest, so a missing benchmark leg must
# not take the whole deploy down. It is reported below instead, next to the
# basis of the book it would have produced.
hard <- character(0)
for (f in files) {
  if (!file.exists(f)) {
    out <- c(out, sprintf("| `%s` | - | - | MISSING |", basename(f)))
    problems <- c(problems, paste(basename(f), "missing"))
    if (f %in% CORE) hard <- c(hard, paste(basename(f), "missing"))
    next
  }
  n <- tryCatch(nrow(suppressWarnings(read_csv(f, show_col_types = FALSE))),
                error = function(e) NA_integer_)
  # Deliberately not modification time: actions/checkout rewrites every file at
  # checkout time, so mtime is always ~0 here and STALE never fired.
  # The last commit that touched the file is the real data age.
  # %ct is epoch seconds — %cI emits a trailing "Z" that strptime %z
  # will not parse, which silently produced NA for every file.
  ts  <- suppressWarnings(system2("git", c("log","-1","--format=%ct","--",f),
                                  stdout = TRUE, stderr = FALSE))
  age <- if (length(ts) == 1 && nzchar(ts) && !is.na(suppressWarnings(as.numeric(ts))))
           round((as.numeric(Sys.time()) - as.numeric(ts)) / 3600, 1)
         else NA_real_
  status <- "OK"
  if (is.na(n) || n == 0) {
    status <- "EMPTY"
    problems <- c(problems, paste(basename(f), "empty"))
    if (f %in% CORE) hard <- c(hard, paste(basename(f), "empty"))
  } else if (!is.na(age) && age > (if (f %in% names(max_age)) max_age[[f]] else 36)) {
    status <- "STALE"
    problems <- c(problems, paste(basename(f), "stale"))
  }
  out <- c(out, sprintf("| `%s` | %s | %s | %s |", basename(f), n, age, status))
}
# A row count cannot catch the failure that matters for the valuation
# inputs: if SEC renames an XBRL concept the fetch still returns one
# row per ticker with every value NA, write_or_keep sees a non-empty
# frame and overwrites the good data. Check coverage, not row count.
if (file.exists("data/sec_financials.csv")) {
  sfin <- tryCatch(read_csv("data/sec_financials.csv", show_col_types = FALSE),
                   error = function(e) NULL)
  if (is.null(sfin) || !"fcf_sec" %in% names(sfin)) {
    problems <- c(problems, "sec_financials unreadable or missing fcf_sec")
    out <- c(out, "", "**DCF inputs:** unreadable.")
  } else {
    cov <- sum(!is.na(sfin$fcf_sec))
    cagr <- if ("rev_cagr_sec" %in% names(sfin)) sum(!is.na(sfin$rev_cagr_sec)) else 0
    out <- c(out, "",
             sprintf("**DCF inputs:** free cash flow %d/%d, revenue CAGR %d/%d.",
                     cov, nrow(sfin), cagr, nrow(sfin)))
    if (cov < 100)
      problems <- c(problems,
                    sprintf("DCF free-cash-flow coverage collapsed to %d/%d", cov, nrow(sfin)))
  }
}

# Per-symbol price coverage. Row counts cannot see this: the file
# can be the right size while individual tickers carry nothing.
# WBS has had ZERO price rows and CRNX eight for over a week, and
# every check passed every night. Both were still scored, ranked
# and displayed, and a 17-observation CRNX was being announced in
# the run log as the best alpha of the day.
# No apostrophes anywhere in this block: it is embedded in the
# shell inside a single-quoted Rscript argument, so one apostrophe
# closes that quote and bash tries to parse the rest as shell.
# That took the nightly down for a day. tools/lint_workflow_r.R
# now refuses the whole file if one reappears.
if (file.exists("data/price_history.csv") &&
    file.exists("data/master_scored.csv")) {
  ph <- tryCatch(read_csv("data/price_history.csv",
                          col_select = c("symbol", "daily_ret"),
                          show_col_types = FALSE), error = function(e) NULL)
  ms <- tryCatch(read_csv("data/master_scored.csv",
                          col_select = "symbol",
                          show_col_types = FALSE), error = function(e) NULL)
  if (!is.null(ph) && !is.null(ms) && nrow(ph) > 0 && nrow(ms) > 0) {
    cov  <- table(ph$symbol[!is.na(ph$daily_ret)])
    ref  <- stats::median(as.numeric(cov))
    none <- setdiff(unique(ms$symbol), names(cov))
    thin <- names(cov)[as.numeric(cov) < 0.5 * ref]
    out <- c(out, "",
             sprintf("**Price coverage:** %d/%d symbols have history (median %d days).",
                     length(unique(ms$symbol)) - length(none),
                     length(unique(ms$symbol)), as.integer(ref)))
    if (length(none))
      out <- c(out, sprintf("No price history at all: %s.",
                            paste(sort(none), collapse = ", ")))
    if (length(thin))
      out <- c(out, sprintf("Under half the median: %s.",
                            paste(sort(thin), collapse = ", ")))
    # Warn, do not fail: a thin feed now costs the symbol its
    # alpha score rather than mis-scoring it. Under 20 paired
    # observations compute_beta returns NA, the residual is left
    # NA, and pct_scale places the symbol at neutral 50 with a
    # confidence weight near zero, so these names drop out of the
    # ranking instead of entering it on raw excess vs SPY.
    # Failing the run would stop a healthy nightly over two
    # stale tickers.
    if (length(none) + length(thin) > 0)
      problems <- c(problems,
                    sprintf("%d symbol(s) with missing or thin price history",
                            length(none) + length(thin)))
    # Fatal ONLY when the pull is so broken the site would be
    # useless anyway.
    #
    # This used to be fatal above 10%, which was a mistake and a
    # costly one. The commit step is gated on this check passing,
    # so a tenth of the universe pulling short stopped the ENTIRE
    # nightly refresh — no price update, no scores, no deploy —
    # and reopened the failure issue every night until someone
    # looked. A coverage warning is a reason to investigate, not a
    # reason to publish nothing: the good data already on disk plus
    # a partial pull beats a site frozen for days.
    #
    # 10% is well inside the range an ordinary flaky Yahoo night
    # produces. Half the universe is not; that is the pull itself
    # failing, and committing it would overwrite good data with
    # rubbish, which is what the gate exists to prevent.
    if (length(none) + length(thin) > 0.5 * length(unique(ms$symbol)))
      hard <- c(hard, sprintf("price coverage collapsed: %d of %d symbols unusable",
                              length(none) + length(thin),
                              length(unique(ms$symbol))))
  }
}

if (file.exists("data/tv_channels.csv")) {
  tv <- tryCatch(read_csv("data/tv_channels.csv", show_col_types = FALSE),
                 error = function(e) NULL)
  if (!is.null(tv) && "is_live" %in% names(tv)) {
    nlive <- sum(as.logical(tv$is_live), na.rm = TRUE)
    out <- c(out, "", sprintf("**Live TV:** %d/%d channels streaming.", nlive, nrow(tv)))
    # Several major broadcasters run 24/7, so zero live means the
    # resolver broke rather than everyone going off air at once.
    if (nlive == 0) problems <- c(problems, "no live TV channels resolved")
  }
}

# UPSTREAM FEED HEALTH. Everything above inspects pipeline OUTPUTS.
# Those get rewritten every night from whatever the caches hold, so
# a dead upstream credential leaves every output present, every row
# count healthy, every age fresh -- and the numbers quietly frozen.
# The Alpha Vantage key stopped answering on 2026-10-06 and the run
# log went on reporting 194/195 full fundamentals for 26 days.
#
# Age comes from the file CONTENT, never from git. A cache that has
# stopped updating is never committed, so its commit age is the age
# of the last SUCCESS and says nothing about today.
feeds <- list(
  # Routed around on 2026-11-04. pe_ratio, pb_ratio, roe and profit_margin now
  # come from SEC XBRL, so this feed going quiet no longer freezes the ranking,
  # and failing the build nightly over it asks for a fix that does not exist --
  # the endpoint is paid now and no key changes that. It still carries analyst
  # consensus, so it is still measured and still reported, just not fatal.
  #
  # The alarm is not removed, it MOVES to sec_cov below. Softening this without
  # guarding what replaced it would trade a noisy alarm for no alarm, which is
  # how the original 30-day freeze went unseen in the first place.
  list(file = "data/av_cache.csv", col = "last_fetched",
       label = "Alpha Vantage fundamentals", warn = 14, dark = 21,
       routed = "sec"),
  # Routed around on 2026-11-05, on a DIFFERENT footing from the one above.
  # Nothing replaced these stories. What changed is that the page stopped
  # presenting them as current: every item in the Market News Feed now carries
  # its own date and the panel header carries the age of the newest story.
  # The harm this gate existed to prevent was an undated month-old snapshot
  # sitting directly beneath a live wire stamped "3m ago", and that harm now
  # has its own guard in the app and its own tests.
  #
  # So this is not "the alarm was annoying". The alarm was asking for a fix
  # that does not exist -- the endpoint is paid now and no key changes that --
  # and it was failing every night, which made the one gate that still means
  # something indistinguishable from the one that never clears.
  #
  # What stays fatal is losing news ALTOGETHER. The exemption holds only while
  # the RSS pull is still answering, graded in news_grade below.
  list(file = "data/market_news.csv", col = "publishedDate",
       label = "Alpha Vantage news", warn = 7, dark = 14,
       routed = "news"),
  # write_history_or_keep in R/00_utils.R now refuses to replace
  # this file with a short or truncated pull, which protects the
  # history but leaves the prices frozen until the upstream
  # recovers. Keeping the good data is the right call; letting it
  # go unreported was how Alpha Vantage stayed dark for 26 days.
  # Thresholds are in calendar days and sized for the longest
  # legitimate market closure, so a holiday weekend cannot trip it.
  list(file = "data/price_history.csv", col = "date",
       label = "Price history", warn = 7, dark = 12)
)
# Is the SEC replacement actually supplying the ratios it took over? Nothing
# checked this. A silent break there puts the page straight back onto vendor
# values that are no longer refreshed, with every other gate still green --
# the exact shape of the bug the replacement was built to fix. Coverage is a
# count of rows carrying at least one filed ratio; it was 181/195 when this
# gate was written, so the fatal bar sits far below the normal operating point
# and only trips on real breakage, not on a few filers missing a concept.
SEC_COV_MIN  <- 0.50   # below this the replacement has failed: fatal
SEC_COV_WARN <- 0.85   # below this it is degraded: reported, not fatal
# Graded in a pure function, with the thresholds passed in rather than read
# from the constants above, so a test can EXECUTE this on synthetic coverage.
# The tests around this file grep it as text, and a grep cannot tell a live
# branch from one guarded by FALSE -- this gate is the only thing standing
# between a dead SEC fetch and a page of silently frozen ratios, so it gets
# run, not matched.
sec_grade <- function(v, n, min_frac, warn_frac) {
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n <= 0)
    return(list(n = 0L, cov = 0L, full = 0L, frac = NA_real_, verdict = "unknown"))
  v <- suppressWarnings(as.numeric(v))
  # No column is not no problem: it means the step that writes it did not run.
  if (!length(v)) v <- rep(0, n)
  cov  <- sum(v > 0, na.rm = TRUE)
  frac <- cov / n
  list(n = n, cov = cov, full = sum(v == 4, na.rm = TRUE), frac = frac,
       verdict = if (frac < min_frac) "dead"
                 else if (frac < warn_frac) "degraded" else "ok")
}
sec_cov <- local({
  f <- "data/master_scored.csv"
  if (!file.exists(f)) return(NULL)
  d <- tryCatch(suppressWarnings(read_csv(f, show_col_types = FALSE)),
                error = function(e) NULL)
  if (is.null(d) || !nrow(d)) return(NULL)
  v <- if ("fundamentals_from_sec" %in% names(d)) d$fundamentals_from_sec else numeric(0)
  sec_grade(v, nrow(d), SEC_COV_MIN, SEC_COV_WARN)
})
# Degraded still counts as carrying the fields; dead and unknown do not.
sec_live <- !is.null(sec_cov) && sec_cov$verdict %in% c("ok", "degraded")

# The Alpha Vantage news exemption rests on the site still having a live news
# surface at all. Graded like the SEC coverage above -- a pure function, RUN
# rather than grepped, so a test can execute it on synthetic dates instead of
# text-matching a branch that might be dead.
NEWS_ALT_MAX_AGE <- 3   # days; the RSS pull runs nightly
news_grade <- function(dates, max_age, today) {
  # Explicit format, because as.Date() RAISES on an unparseable string rather
  # than returning NA, and suppressWarnings does not catch an error. Without
  # it a single malformed date in stock_news.csv kills the verifier outright
  # -- turning "the news feed wrote something odd" into a dead nightly.
  d <- suppressWarnings(as.Date(substr(as.character(dates), 1, 10),
                                format = "%Y-%m-%d"))
  d <- d[!is.na(d)]
  # No parseable date is not "no news": it means the pull wrote something this
  # check cannot read, which is a worse state than a known-old file.
  if (!length(d)) return(list(age = NA_real_, verdict = "unknown"))
  age <- as.numeric(today - max(d))
  list(age = age, verdict = if (age > max_age) "dead" else "ok")
}
news_alt <- local({
  f <- "data/stock_news.csv"
  if (!file.exists(f)) return(NULL)
  d <- tryCatch(suppressWarnings(read_csv(f, show_col_types = FALSE)),
                error = function(e) NULL)
  if (is.null(d) || !nrow(d) || !("published_parsed" %in% names(d))) return(NULL)
  news_grade(d$published_parsed, NEWS_ALT_MAX_AGE, Sys.Date())
})
news_live <- !is.null(news_alt) && identical(news_alt$verdict, "ok")

# Each entry names what took over and whether that thing is working RIGHT NOW.
# A dark feed is let off only by a replacement that is live; the moment it is
# not, the feed is fatal again and the replacement raises its own alarm below,
# so a double failure is never quieter than a single one. The note is built
# only in the live branch, because the live branch is the only one where the
# objects it reads are guaranteed to exist.
replacements <- list(
  sec = list(
    live = sec_live,
    note = if (sec_live)
      sprintf("its ratios now come from SEC filings for %d of %d names",
              sec_cov$cov, sec_cov$n) else ""),
  news = list(
    live = news_live,
    note = if (news_live)
      sprintf(paste("the app now dates that panel instead of implying it is current;",
                    "live headlines come from RSS, last answered %.0f day(s) ago"),
              news_alt$age) else "")
)

dark <- character(0)
out <- c(out, "", "### Upstream feeds", "",
         "| Source | Last answered | Age (d) | Status |",
         "|---|---|---:|---|")
for (fd in feeds) {
  if (!file.exists(fd$file)) {
    out <- c(out, sprintf("| %s | - | - | MISSING |", fd$label))
    next
  }
  dd <- tryCatch(suppressWarnings(
           read_csv(fd$file, show_col_types = FALSE)),
         error = function(e) NULL)
  if (is.null(dd) || !(fd$col %in% names(dd)) || nrow(dd) == 0) {
    out <- c(out, sprintf("| %s | - | - | UNREADABLE |", fd$label))
    next
  }
  # Timestamps appear as both dates and ISO datetimes, so take the
  # leading 10 characters. The format is then stated rather than guessed:
  # as.Date() RAISES on an unparseable string instead of returning NA, and
  # suppressWarnings does not catch an error, so one junk cell in any feed
  # file killed the verifier here and the NO DATES branch below could never
  # be reached. With the format given, a bad cell becomes NA and that branch
  # does its job.
  seen <- suppressWarnings(max(as.Date(
            substr(as.character(dd[[fd$col]]), 1, 10),
            format = "%Y-%m-%d"), na.rm = TRUE))
  if (!is.finite(as.numeric(seen))) {
    out <- c(out, sprintf("| %s | - | - | NO DATES |", fd$label))
    next
  }
  age <- as.numeric(Sys.Date() - seen)
  st <- if (age >= fd$dark) "DARK"
        else if (age >= fd$warn) "STALE" else "ok"
  out <- c(out, sprintf("| %s | %s | %d | %s |",
                        fd$label, format(seen), age, st))
  # A feed whose fields have a working replacement is reported, not fatal.
  # Only while the replacement is actually working: if it is not, this stays
  # fatal and sec_cov raises its own alarm below, so a double failure is
  # never quieter than a single one.
  repl <- if (!is.null(fd$routed)) replacements[[fd$routed]] else NULL
  if (identical(st, "DARK") && !is.null(repl) && isTRUE(repl$live)) {
    problems <- c(problems, sprintf("%s silent %d days (%s)",
                                    fd$label, age, repl$note))
  } else if (identical(st, "DARK")) {
    # Everything NOT routed around stays fatal, which is the whole point of
    # the clause above being narrow. Dropping this branch once already made
    # every dark feed unreportable while the summary still printed "DARK".
    dark <- c(dark, sprintf("%s silent %d days", fd$label, age))
  } else if (identical(st, "STALE")) {
    problems <- c(problems,
                  sprintf("%s last answered %d days ago", fd$label, age))
  }
}
# Handed to a later step rather than stopped on here. A dead
# third-party credential must not block publication: the pipeline
# still regenerated everything it could, and withholding all of it
# would take the whole site down over one panel.
if (is.null(sec_cov) || identical(sec_cov$verdict, "unknown")) {
  out <- c(out, "", paste("**SEC fundamentals: cannot tell.**",
                          "data/master_scored.csv is missing, empty or unreadable."))
  dark <- c(dark, "SEC fundamentals coverage unknown")
} else {
  out <- c(out, "", sprintf(
    "SEC fundamentals: %d of %d names carry a filed ratio (%.0f%%), %d have all four.",
    sec_cov$cov, sec_cov$n, 100 * sec_cov$frac, sec_cov$full))
  if (identical(sec_cov$verdict, "dead")) {
    out <- c(out, "", sprintf(paste("**The SEC replacement is supplying almost nothing",
                                    "(%.0f%%, floor %.0f%%).** The valuation ratios have",
                                    "fallen back to vendor data that is no longer refreshed."),
                              100 * sec_cov$frac, 100 * SEC_COV_MIN))
    dark <- c(dark, sprintf("SEC fundamentals coverage %.0f%%", 100 * sec_cov$frac))
  } else if (identical(sec_cov$verdict, "degraded")) {
    problems <- c(problems, sprintf("SEC fundamentals coverage %.0f%% (normally above %.0f%%)",
                                    100 * sec_cov$frac, 100 * SEC_COV_WARN))
  }
}

# The other half of the news exemption. Reported in its own block rather than
# as a feed row, because it is not a source the ranking reads -- it is the
# thing that makes a dark Alpha Vantage survivable, exactly as SEC coverage is
# for the ratios. If this goes quiet the exemption above lapses on its own AND
# this says so, so the two failures are louder together than either alone.
if (is.null(news_alt) || identical(news_alt$verdict, "unknown")) {
  out <- c(out, "", paste("**Live news: cannot tell.**",
                          "data/stock_news.csv is missing, empty, or carries no",
                          "date this check can read."))
  dark <- c(dark, "Live news coverage unknown")
} else {
  out <- c(out, "", sprintf("Live news: RSS last answered %.0f day(s) ago.",
                            news_alt$age))
  if (identical(news_alt$verdict, "dead")) {
    out <- c(out, "", sprintf(paste("**The RSS news pull has stopped too (%.0f days,",
                                    "floor %d).** The nightly Alpha Vantage snapshot was",
                                    "already frozen, so the site now has no current news",
                                    "from any source."),
                              news_alt$age, NEWS_ALT_MAX_AGE))
    dark <- c(dark, sprintf("Live news silent %.0f days", news_alt$age))
  }
}

gh_out <- Sys.getenv("GITHUB_OUTPUT")
if (nzchar(gh_out) && length(dark) > 0)
  cat(sprintf("dark_feeds=%s\n", paste(dark, collapse = "; ")),
      file = gh_out, append = TRUE)

# PROVENANCE. Every check above inspects files sitting in the
# working tree, which a fresh checkout supplies whether or not this
# run produced them. So all of it passes when the pipeline was
# skipped. On 2026-10-29 it did exactly that: the install step
# failed, the pipeline never ran, every check here went green
# against data committed two nights earlier, and the commit step
# published "Auto-update: Daily alpha refresh 2026-10-29" whose
# entire content was a reshuffled manifest. Tie the verdict to the
# run that is executing.
stamp <- "data/.run_stamp"
run_id <- Sys.getenv("GITHUB_RUN_ID")
if (!file.exists(stamp)) {
  hard <- c(hard, "pipeline never ran (no run stamp)")
} else {
  stamped <- trimws(readLines(stamp, warn = FALSE)[1])
  if (nzchar(run_id) && !identical(stamped, run_id)) {
    hard <- c(hard, sprintf("run stamp is from run %s, not %s",
                            stamped, run_id))
  } else {
    # The stamp proves the pipeline STARTED. Whether it achieved
    # anything is a separate question, so count the core files it
    # actually rewrote. Partial credit is deliberate here: one
    # rewritten core file is enough to publish, zero is not.
    ref <- file.info(stamp)$mtime
    cand <- Sys.glob("data/*.csv")
    mt <- file.info(cand)$mtime
    rewrote <- cand[!is.na(mt) & mt >= ref]
    core_fresh <- intersect(CORE, rewrote)
    out <- c(out, "",
             sprintf("**Provenance:** %d/%d core files rewritten by this run.",
                     length(core_fresh), length(CORE)))
    if (length(core_fresh) == 0) {
      hard <- c(hard, "pipeline ran but rewrote no core data file")
    } else {
      cold <- setdiff(CORE, rewrote)
      if (length(cold) > 0)
        problems <- c(problems, paste("not rewritten this run:",
                       paste(basename(cold), collapse = ", ")))
    }
  }
}
# END PROVENANCE. test-pipeline-provenance.R lifts everything from the
# PROVENANCE banner down to this line and executes it against scratch trees
# that hold only stub CSVs. A check inserted above this marker therefore runs
# inside those fixtures, where it has no book to read: the shrink-only check
# below spent one commit up there, flagging every fixture for having no
# corrected column. Put new checks BELOW this line.

out <- c(out, "")

# ── Corrections may only shrink ──────────────────────────────────────────────
#
# Every published *_nw column is a t-statistic divided by sqrt of a variance
# ratio, and the app calls the uncorrected figure "an upper bound on the true
# significance" in three places. A ratio below 1 -- real, and reachable, since
# negative autocorrelation at the published lag produces it -- turns that
# division into a MAGNIFICATION published under the name Newey-West.
#
# Both instances shipped together on 2026-12-02:
#   backtest_components.csv  "Positive-alpha streak"  vif 0.7335  1.011 -> 1.180
#   backtest_equity_stats.csv excess_t_nw             vif 0.6892  2.002 -> 2.411
# The second crossed t_crit_95 = 2.3646 at 7 degrees of freedom, so it turned a
# statistic that does not clear the 95% bar into one that does.
#
# This lives HERE and not in tests/ because the nightly runs the unit tests
# BEFORE the pipeline: a bound on a published figure, asserted there, reads the
# previous night's file, so the first run after a fix fails on a book the fix
# had not yet regenerated and keeps failing until someone edits the test. This
# runs after the pipeline, so it reads what this run just wrote. The code-level
# half of the same invariant is in tests/testthat/test-overlap-correction.R.
shrink_pairs <- list(
  list(f = "backtest_components.csv",   raw = "t_stat",         nw = "t_stat_nw"),
  list(f = "reversal_results.csv",      raw = "ic_t",           nw = "ic_t_nw"),
  list(f = "reversal_results.csv",      raw = "ls_t",           nw = "ls_t_nw"),
  list(f = "backtest_headline.csv",     raw = "ic_t_stat",      nw = "ic_t_stat_nw"),
  list(f = "backtest_equity_stats.csv", raw = "excess_t",       nw = "excess_t_nw"),
  list(f = "backtest_equity_stats.csv", raw = "edge_vs_univ_t", nw = "edge_vs_univ_t_nw"))

# Returns the breaches it found plus how many pairs it could look at, so the
# caller appends to `problems` itself rather than reaching back into the global
# frame from inside local().
check_shrink_only <- function(pairs) {
  found <- character(0); checked <- 0L
  for (pr in pairs) {
    path <- file.path("data", pr$f)
    if (!file.exists(path)) next
    d <- try(utils::read.csv(path, stringsAsFactors = FALSE), silent = TRUE)
    if (inherits(d, "try-error")) next
    # A book from before the correction carries no *_nw column. That is not a
    # breach, so it passes over -- but `checked` is what stops every pair
    # passing over in silence.
    if (!all(c(pr$raw, pr$nw) %in% names(d))) next
    raw <- suppressWarnings(as.numeric(d[[pr$raw]]))
    nw  <- suppressWarnings(as.numeric(d[[pr$nw]]))
    keep <- is.finite(raw) & is.finite(nw)
    if (!any(keep)) next
    checked <- checked + 1L
    # Equality is the floored case and is correct; 1e-9 absorbs the CSV round
    # trip and nothing more.
    bad <- which(keep & abs(nw) > abs(raw) + 1e-9)
    if (length(bad)) {
      w <- bad[which.max(abs(nw[bad]))]
      found <- c(found, sprintf(
        "%s: %s exceeds %s on %d row(s), worst %.3f vs %.3f -- a correction that enlarges its input",
        pr$f, pr$nw, pr$raw, length(bad), abs(nw[w]), abs(raw[w])))
    }
  }
  list(found = found, checked = checked)
}

shrink <- check_shrink_only(shrink_pairs)
# A breach goes to `hard`, not `problems`. Everything appended to `problems` is
# printed into the step summary and then dropped: the script's only stop() reads
# `hard`, so the first version of this check detected both live breaches, named
# them with exact values, and exited 0. A green verify step blessing a
# magnified statistic is the failure this check was written to prevent, so it
# has to be the kind of problem that stops the run. Safe to be fatal because
# the floor in R/05_backtest.R makes |t_nw| <= |t_raw| hold by construction, so
# a regenerated book cannot breach -- the alarm can always clear.
if (shrink$checked < length(shrink_pairs)) {
  # Coverage, not just non-zero coverage. `checked == 0` alone let the check
  # degrade from six pairs to one while still reporting success.
  hard <- c(hard, sprintf(
    "shrink-only check covered %d of %d raw/corrected pairs; the rest are missing a file or a column",
    shrink$checked, length(shrink_pairs)))
} else if (length(shrink$found) > 0) {
  hard <- c(hard, shrink$found)
} else {
  out <- c(out,
           sprintf("**Corrections:** %d corrected/raw pair(s) checked, none enlarges its input.",
                   shrink$checked))
}

# ── Fundamental blend ────────────────────────────────────────────────────────
#
# Below the END PROVENANCE sentinel, where output checks belong.
#
# fundamental_score is a weighted mean over the components that have data, with
# the weights renormalised, so two states are structurally impossible and both
# mean the blend is broken rather than the data being thin: coverage outside
# [0, 1], and a score published for a name with no usable component at all.
# The second is worth naming -- rowSums of nothing is 0, so a broken blend
# publishes a confident 0.00, which on this axis reads as the worst name in the
# universe rather than an absent measurement.
fb_path <- "data/master_scored.csv"
if (file.exists(fb_path)) {
  fb <- try(utils::read.csv(fb_path, stringsAsFactors = FALSE), silent = TRUE)
  if (!inherits(fb, "try-error") &&
      all(c("fundamental_score", "fundamental_coverage") %in% names(fb))) {
    fcov <- suppressWarnings(as.numeric(fb$fundamental_coverage))
    fsc  <- suppressWarnings(as.numeric(fb$fundamental_score))
    off <- which(is.finite(fcov) & (fcov < -1e-9 | fcov > 1 + 1e-9))
    if (length(off))
      hard <- c(hard, sprintf(
        "fundamental_coverage outside [0,1] on %d row(s), worst %.4f",
        length(off), fcov[off][which.max(abs(fcov[off] - 0.5))]))
    ghost <- which(is.finite(fcov) & fcov <= 1e-9 & is.finite(fsc))
    if (length(ghost))
      hard <- c(hard, sprintf(
        "%d name(s) carry a fundamental_score with zero component coverage (e.g. %s = %.2f) -- a score blended from nothing",
        length(ghost), fb$symbol[ghost[1]], fsc[ghost[1]]))
    # The valuation component is a cross-sectional percentile. A handful of
    # distinct values means it has been reverted to buckets, which put 47% of
    # priced names on one score. Not fatal: a genuinely tiny universe would
    # look the same, and the executing guard is test-fundamental-blend.R.
    if ("pe_score" %in% names(fb)) {
      ps <- suppressWarnings(as.numeric(fb$pe_score))
      npr <- sum(is.finite(ps)); nd <- length(unique(ps[is.finite(ps)]))
      if (npr >= 50 && nd <= 10)
        problems <- c(problems, sprintf(
          "pe_score has only %d distinct values across %d priced names, which is bucketing, not a percentile",
          nd, npr))
      else if (npr >= 50)
        out <- c(out, "", sprintf(
          "**Valuation:** pe_score spans %d distinct values across %d priced names; %d abstain.",
          nd, npr, sum(!is.finite(ps))))
    }
  }
}


# ── Return basis ─────────────────────────────────────────────────────────────
#
# Below the END PROVENANCE sentinel, where output checks belong.
#
# Every return in the pipeline is a ratio of Yahoo's `adjusted` column, so a
# dividend is carried as return rather than as a price drop the momentum model
# reads as weakness. `adjusted` itself is not published -- `adj_factor`
# (adjusted/close) is -- and that is what makes the basis checkable from the
# published file alone, because
#     adjusted/lag(adjusted) == (close * f) / (lag(close) * lag(f))
# so daily_ret must equal the ratio implied by the published close and factor.
# Measured on the 2026-12-03 book: exact to 6.8e-16 across 142,856 rows, while
# 53,553 of those rows (37.5%, over 77 of 192 symbols) differ from the
# price-only ratio. So the identity is NOT satisfied by a close-only series --
# it has something real to fail against, which a mere column-presence check
# would not.
#
# The levels are the other half of the design: ma20/ma50/ma200/rsi14/bb_* are
# prices and stay on close, because a dividend-adjusted level is not a number
# any share ever traded at. bb_mid is the 20-bar mean of close, which pins it:
# it matches SMA(close) to 2.2e-16 and sits up to 19.1% from SMA(adjusted).
rb_path <- "data/price_history.csv"
if (file.exists(rb_path)) {
  rb <- try(utils::read.csv(rb_path, stringsAsFactors = FALSE), silent = TRUE)
  if (inherits(rb, "try-error") || nrow(rb) == 0) {
    problems <- c(problems, "price_history.csv unreadable or empty; basis unchecked")
  } else if (!"adj_factor" %in% names(rb)) {
    # Absent means one of two different things and they must not share an
    # alarm. write_history_or_keep refuses to overwrite a good file with a
    # short upstream pull and keeps the rows already on disk; such a kept file
    # predates this column, and failing the run for it would be an alarm that
    # cannot clear until an unrelated upstream problem resolves. A file this
    # run actually wrote has no such excuse. The run stamp's mtime separates
    # the two exactly, so neither case has to be guessed at from dates.
    kept <- file.exists(stamp) &&
      !is.na(file.info(rb_path)$mtime) &&
      file.info(rb_path)$mtime < file.info(stamp)$mtime
    if (kept)
      problems <- c(problems, paste("price_history.csv has no adj_factor column",
        "and was not rewritten this run: a kept file from before the",
        "total-return basis landed"))
    else
      hard <- c(hard, paste("price_history.csv was written this run without an",
        "adj_factor column: the return basis is no longer recorded in the file"))
  } else {
    f  <- suppressWarnings(as.numeric(rb$adj_factor))
    cl <- suppressWarnings(as.numeric(rb$close))
    dr <- suppressWarnings(as.numeric(rb$daily_ret))
    ok <- is.finite(f) & is.finite(cl) & cl > 0 & f > 0
    o  <- order(rb$symbol, rb$date)
    sy <- rb$symbol[o]; fo <- f[o]; co <- cl[o]; dro <- dr[o]; oko <- ok[o]
    prev <- c(FALSE, sy[-1] == sy[-length(sy)])          # same symbol as row above
    use  <- prev & oko & c(FALSE, oko[-length(oko)]) & is.finite(dro)
    recon <- (co * fo) / (c(NA, co[-length(co)]) * c(NA, fo[-length(fo)])) - 1
    use <- use & is.finite(recon)
    n_id <- sum(use)
    if (n_id < 1000) {
      problems <- c(problems, sprintf(
        "basis identity had only %d usable rows; not checked", n_id))
    } else {
      dev <- abs(dro[use] - recon[use])
      off <- sum(dev > 1e-9)
      # 1e-9 is ~1e7 times the 6.8e-16 the identity actually achieves, so this
      # tolerance is loose enough to never fire on float noise and tight
      # enough that a different basis cannot slip under it.
      if (off > 0)
        hard <- c(hard, sprintf(
          "daily_ret does not match the total-return ratio implied by close and adj_factor on %d of %d rows (worst %.3g): the published returns are not on the basis the file records",
          off, n_id, max(dev)))
      # The identity above is satisfied trivially if the factor never moves,
      # which is what a paywalled or degenerate feed looks like: adjusted
      # silently equal to close for every name. Dividends are not optional in
      # a 195-name US universe over three years -- 77 of 195 symbols showed
      # one on 2026-12-03 -- so a universe-wide absence is a dead feed, not a
      # market in which nobody paid.
      # Measured on the FACTOR, not on the published returns. Deriving it from
      # daily_ret instead reports the wrong cause: if daily_ret were reverted
      # to a close-only ratio it would stop differing from the price-only one,
      # and a test phrased over that difference would blame a flat adj_factor
      # for a change that never touched it. What "dead feed" means is that f
      # itself never steps, so that is the quantity.
      fmoved <- tapply(fo[oko], sy[oko],
                       function(v) diff(range(v)) > 1e-9)
      n_sym   <- sum(fmoved, na.rm = TRUE)
      tot_sym <- length(fmoved)
      if (n_sym == 0)
        hard <- c(hard, paste("adj_factor is constant within every symbol in",
          "the history: `adjusted` is not carrying dividends anywhere, so the",
          "basis is cosmetic and every return is price-only in disguise"))
      else if (n_sym < 20)
        problems <- c(problems, sprintf(
          "adj_factor steps on only %d of %d symbols (77 of 195 on 2026-12-03); the feed may be degrading",
          n_sym, tot_sym))
      else if (off == 0)
        out <- c(out, "", sprintf(
          "**Return basis:** daily_ret matches close x adj_factor on %d/%d rows; adj_factor steps on %d of %d symbols.",
          n_id - off, n_id, n_sym, tot_sym))
    }

    # Levels must still be prices. bb_mid is SMA(close, 20) by construction;
    # if a level were switched to the adjusted series it would track
    # SMA(close * f) instead, which on a payer differs by percent, not by
    # float noise.
    if (all(c("bb_mid") %in% names(rb))) {
      bm <- suppressWarnings(as.numeric(rb$bb_mid))[o]
      sma <- function(v, k = 20) {
        cs <- cumsum(ifelse(is.finite(v), v, 0))
        c(rep(NA_real_, k - 1), (cs[k:length(v)] -
          c(0, cs[seq_len(length(v) - k)])) / k)
      }
      worst_c <- 0; worst_a <- 0; nchk <- 0
      for (s in unique(sy[oko])) {
        i <- which(sy == s & oko)
        if (length(i) < 40) next
        sc <- sma(co[i]); sa <- sma(co[i] * fo[i]); bb <- bm[i]
        g <- is.finite(sc) & is.finite(sa) & is.finite(bb) & sc > 0 & sa > 0
        if (!any(g)) next
        nchk <- nchk + sum(g)
        worst_c <- max(worst_c, max(abs(bb[g] / sc[g] - 1)))
        worst_a <- max(worst_a, max(abs(bb[g] / sa[g] - 1)))
      }
      if (nchk > 1000) {
        if (worst_c > 1e-6 && worst_a < worst_c)
          hard <- c(hard, sprintf(
            "bb_mid tracks the dividend-adjusted series (rel err %.3g) better than close (%.3g): a price level was moved onto the total-return basis",
            worst_a, worst_c))
        else if (worst_c > 1e-6)
          problems <- c(problems, sprintf(
            "bb_mid departs from SMA(close, 20) by %.3g, matching neither basis", worst_c))
      }
    }
  }
}

# ── Backtest basis ───────────────────────────────────────────────────────────
#
# Below the END PROVENANCE sentinel, where output checks belong.
#
# Until 2026-12-04 the walk-forward scored its formation window on raw excess
# vs SPY while the live model ranked on the beta-adjusted residual: all three
# callers that read alpha_history dropped daily_ret and spy_ret, so
# score_formation's test for them was never true and the branch was dead. The
# site reported the result as "risk-adjusted excess return" and published a
# negative verdict about a quantity the backtest had never measured.
#
# The reason this needs a check HERE rather than a stop() in the producer is
# that a stop() in the producer does not stop anything. Every backtest call in
# daily-update.yml is wrapped in a tryCatch that only message()s, and the copy
# step ships data/ whether or not they ran. A refusal therefore leaves
# YESTERDAY's book on disk and the job green -- so the failure mode is not a
# wrong number, it is a correct number from the wrong vintage, which is exactly
# what a presence check cannot see.
#
# forward_basis is the producer's own statement of what it measured. Absent
# means a pre-fix book.
bb_path <- "data/backtest_headline.csv"
if (file.exists(bb_path)) {
  bb <- try(utils::read.csv(bb_path, stringsAsFactors = FALSE), silent = TRUE)
  if (inherits(bb, "try-error") || nrow(bb) == 0) {
    problems <- c(problems, "backtest_headline.csv unreadable or empty; basis unchecked")
  } else {
    fb <- if ("forward_basis" %in% names(bb)) as.character(bb$forward_basis)[1] else NA_character_
    # Did THIS run write it? Same mtime comparison the provenance block uses.
    bb_fresh <- file.exists(stamp) && !is.na(file.info(bb_path)$mtime) &&
      file.info(bb_path)$mtime >= file.info(stamp)$mtime
    if (identical(fb, "beta_adjusted_residual")) {
      # The basis is claimed. Check the claim is not vacuous: the hedged and
      # unhedged figures must be present AND different, because they coincide
      # only if beta is 1 for every bucket, which no real book produces.
      need <- c("q1_ann_alpha", "q5_ann_alpha", "q1_ann_excess", "q5_ann_excess")
      if (!all(need %in% names(bb))) {
        hard <- c(hard, paste("backtest_headline.csv claims the residual basis but is",
          "missing", paste(setdiff(need, names(bb)), collapse = ", "),
          "-- the claim cannot be checked against anything"))
      } else {
        d1 <- suppressWarnings(as.numeric(bb$q1_ann_alpha[1]) - as.numeric(bb$q1_ann_excess[1]))
        d5 <- suppressWarnings(as.numeric(bb$q5_ann_alpha[1]) - as.numeric(bb$q5_ann_excess[1]))
        if (!is.finite(d1) || !is.finite(d5)) {
          problems <- c(problems, "backtest basis figures are not both finite; difference unchecked")
        } else if (abs(d1) < 1e-9 && abs(d5) < 1e-9) {
          hard <- c(hard, paste("backtest_headline.csv says forward_basis is the",
            "beta-adjusted residual, but the hedged and unhedged returns are",
            "identical in both the top and bottom bucket -- the label is set and",
            "the hedge was not applied"))
        } else {
          out <- c(out, "", sprintf(
            "**Backtest basis:** beta-adjusted residual; hedging moves the top bucket %+.2fpp and the bottom %+.2fpp a year.",
            100 * d1, 100 * d5))
        }
      }
    } else if (bb_fresh) {
      hard <- c(hard, sprintf(paste("backtest_headline.csv was written this run with",
        "forward_basis = %s. The walk-forward must score the same quantity the",
        "live model ranks on, or the page's risk-adjusted claim is about a",
        "measurement nobody made."), if (is.na(fb)) "absent" else fb))
    } else {
      # Not rewritten this run: the backtest was skipped and this is the
      # previous book. Reported, not fatal -- the app reads forward_basis and
      # describes a pre-fix book honestly, and a validation failure is not
      # allowed to block the data refresh. Self-clearing once a run produces a
      # book of its own.
      problems <- c(problems, paste("backtest_headline.csv records no residual basis",
        "and was not rewritten this run: the published walk-forward is a pre-2026-12-04",
        "vintage measured on raw excess. The page says so, but the backtest is stale"))
    }
  }
}
if (length(problems) > 0) {
  out <- c(out, sprintf("**%d issue(s):** %s", length(problems),
                        paste(problems, collapse = "; ")))
} else {
  out <- c(out, "All outputs present and fresh.")
}
cat(paste(out, collapse = "\n"), "\n")
sf <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(sf)) writeLines(out, sf)

# Record that the checks above actually ran and reached a verdict.
#
# Without this the pipeline cannot tell "checked, all clean" from "never
# checked": both leave dark_feeds unset, so the dark-feed gate is skipped
# either way. That is exactly how the oversized -e block hid for seven nights.
# A later step requires this to be 1, so an absent verdict fails the run
# instead of passing silently.
gh_out <- Sys.getenv("GITHUB_OUTPUT")
if (nzchar(gh_out))
  cat("verify_ran=1\n", file = gh_out, append = TRUE)
# Report red when a file the app cannot run without is missing or
# empty. Previously every problem was written to the summary and the
# job still went green, so a source returning zero rows looked
# identical to a healthy night.
if (length(hard) > 0)
  stop("Core data unusable: ", paste(hard, collapse = "; "))
