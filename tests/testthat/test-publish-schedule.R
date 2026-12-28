# The nightly's publishing schedule is load-bearing, and nothing used to pin it.
#
# The 21:30 UTC slot sat 30 minutes after the US close. GitHub defers scheduled
# runs 3-4 h under load, which put the price fetch at +3.8 to +5.0 h after the
# close -- and measured over 40 published commits, EVERY run that landed 4.3-5.3 h
# after a close missed that session (2026-12-17, -18, -23, -24), because the
# vendor had withdrawn the live bar and not yet posted the finalized EOD one.
# So roughly three nights in five published a book one full session stale while
# the run, the commit subject and every gate reported success.
#
# Moving the cron fixed it, and moving the cron back would silently un-fix it:
# the whole suite passed with the bad slot in place, because no assertion read
# the schedule at all. These tests read it. The predicate is tested against
# fixtures as well as the live file, so it cannot rot into a no-op that passes
# because it is looking at nothing -- the failure mode this repo has hit before.

wf_file <- repo_path(".github", "workflows", "daily-update.yml")

# Minutes from UTC midnight for a 5-field "M H * * *" cron. Returns NA for any
# cron this check cannot reason about (ranges, steps, lists in the hour or
# minute field) rather than guessing -- an unparseable slot must not read as a
# safe one.
cron_minutes <- function(expr) {
  f <- strsplit(trimws(expr), "\\s+")[[1]]
  if (length(f) != 5L) return(NA_integer_)
  if (!grepl("^[0-9]+$", f[1]) || !grepl("^[0-9]+$", f[2])) return(NA_integer_)
  m <- as.integer(f[1]); h <- as.integer(f[2])
  if (is.na(m) || is.na(h) || m > 59L || h > 23L) return(NA_integer_)
  h * 60L + m
}

cron_exprs <- function(lines) {
  hit <- grep("^\\s*-\\s*cron:", lines, value = TRUE)
  trimws(gsub("^\\s*-\\s*cron:\\s*['\"]?([^'\"]*)['\"]?\\s*$", "\\1", hit))
}

US_CLOSE_MIN <- 21L * 60L          # 21:00 UTC, the EST close
MIN_HOURS_AFTER_CLOSE <- 6         # below this the vendor had not posted, every time
EDT_DEADZONE <- c(20L * 60L, 21L * 60L + 15L)  # [20:00, 21:15) UTC

hours_after_close <- function(mins) (((mins - US_CLOSE_MIN) %% 1440L) / 60)

# The verdict under test. TRUE means the schedule is safe to publish on.
schedule_problems <- function(lines) {
  ex <- cron_exprs(lines)
  p <- character(0)
  if (length(ex) < 2L)
    p <- c(p, sprintf("only %d scheduled slot(s); a single attempt lands or misses on the vendor's posting time", length(ex)))
  for (e in ex) {
    mm <- cron_minutes(e)
    if (is.na(mm)) { p <- c(p, sprintf("cron '%s' is not a plain daily M H slot", e)); next }
    ha <- hours_after_close(mm)
    if (ha < MIN_HOURS_AFTER_CLOSE)
      p <- c(p, sprintf("cron '%s' fetches %.1f h after the close, inside the measured miss band", e, ha))
    if (mm >= EDT_DEADZONE[1] && mm < EDT_DEADZONE[2])
      p <- c(p, sprintf("cron '%s' is in the 20:00-21:15 UTC band, where last_finished_session()'s fixed 21:15 cutoff withholds a finished session under EDT", e))
  }
  p
}

test_that("the live workflow's schedule is outside the measured miss band", {
  skip_if_not(file.exists(wf_file), "workflow not present")
  lines <- readLines(wf_file, warn = FALSE)
  ex <- cron_exprs(lines)
  expect_gte(length(ex), 2L)
  probs <- schedule_problems(lines)
  expect_equal(probs, character(0), info = paste(probs, collapse = "; "))
})

test_that("every live slot is a plain daily slot this check can actually read", {
  skip_if_not(file.exists(wf_file), "workflow not present")
  ex <- cron_exprs(readLines(wf_file, warn = FALSE))
  skip_if(length(ex) == 0L, "no cron lines")
  # If this fails the check above is vacuous: NA minutes are reported as a
  # problem, but only because they are unreadable, not because they are unsafe.
  expect_true(all(!is.na(vapply(ex, cron_minutes, integer(1)))))
})

# ── Positive controls ────────────────────────────────────────────────────────
# Each asserts the check FAILS on a schedule that is known-bad. Without these,
# the block above would keep passing if cron_exprs() ever stopped matching and
# returned nothing: zero slots, zero problems, green.

mk_wf <- function(crons) {
  c("name: x", "on:", "  schedule:",
    paste0("    - cron: '", crons, "'"),
    "  workflow_dispatch:", "jobs: {}")
}

test_that("the check rejects the exact slot that caused the staleness", {
  p <- schedule_problems(mk_wf(c("30 21 * * *", "23 11 * * *")))
  expect_true(any(grepl("miss band", p)))
  expect_true(any(grepl("0\\.5 h", p)))
})

test_that("the check rejects a single slot even when that slot is late enough", {
  p <- schedule_problems(mk_wf("23 4 * * *"))
  expect_true(any(grepl("only 1 scheduled slot", p)))
})

test_that("the check rejects the EDT dead zone, which is late by the close test", {
  # 20:30 UTC is 23.5 h after the PREVIOUS close, so the miss-band rule passes
  # it. Only the dead-zone rule catches it. This is why both rules exist.
  p <- schedule_problems(mk_wf(c("30 20 * * *", "23 11 * * *")))
  expect_true(any(grepl("20:00-21:15", p)))
  expect_false(any(grepl("miss band", p)))
})

test_that("the check rejects a slot it cannot parse rather than passing it", {
  p <- schedule_problems(mk_wf(c("*/15 * * * *", "23 11 * * *")))
  expect_true(any(grepl("not a plain daily", p)))
})

test_that("the check passes the schedule actually in use", {
  expect_equal(schedule_problems(mk_wf(c("23 4 * * *", "23 11 * * *"))), character(0))
})

test_that("hours_after_close wraps across midnight the way the close does", {
  expect_equal(hours_after_close(21L * 60L + 30L), 0.5)      # 21:30 -> +0.5 h
  expect_equal(hours_after_close(4L * 60L + 23L), 7.3833333, tolerance = 1e-5)
  expect_equal(hours_after_close(11L * 60L + 23L), 14.383333, tolerance = 1e-5)
  expect_equal(hours_after_close(21L * 60L), 0)
})
