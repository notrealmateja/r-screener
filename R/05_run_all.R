# =============================================================================
# 05_run_all.R — the whole pipeline, once, in the nightly's order
#
#   Rscript R/05_run_all.R       (any directory inside the checkout works)
#   source("R/05_run_all.R")     (in a session where SOURCED_BY_MASTER is unset)
#
# Under SOURCED_BY_MASTER this file only defines run_all(). That is the same
# guard every module's auto-run sits behind, and it is what the README's
# command needs: the command sets the flag, sources every file in R/ (this one
# included), then calls each module itself.
#
# This file used to call run_module1() to run_module3() at top level,
# unguarded, so the README's command ran those three modules twice against
# live APIs. It then called build_master_score(), which is defined nowhere, so
# the module 4 step always failed. Finally it overwrote data/meta.rds with
# n_stocks = 0. run_module4() writes both meta.rds files itself, so nothing in
# this file writes anything.
#
# The order and arguments match the run step of
# .github/workflows/daily-update.yml. The nightly sources its own explicit list
# and does not use this file.
# =============================================================================

run_all <- function() {
  t0 <- Sys.time()
  message("EdgeScreener pipeline started ", format(t0, "%Y-%m-%d %H:%M:%S"))

  fund_data <- run_module1()
  run_module2(fund_data$symbol)
  run_module_polygon(fund_data$symbol)
  run_module3(fund_data$symbol)
  master <- run_module4()

  message("Pipeline complete in ",
          round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1),
          " min, ", nrow(master), " stocks scored. ",
          "Launch the app with shiny::runApp('app')")
  invisible(master)
}

if (!exists("SOURCED_BY_MASTER")) {
  # Stops each module from running itself as it is sourced; run_all() runs
  # them. Assigned globally because the modules check for it where source()
  # evaluates them, which is the global environment.
  assign("SOURCED_BY_MASTER", TRUE, envir = globalenv())

  # The modules are found the way repo_file() finds the repository root: the
  # nearest R/00_utils.R at or above the working directory.
  if (!exists("repo_file", mode = "function")) local({
    d <- normalizePath(".", winslash = "/")
    while (!file.exists(file.path(d, "R", "00_utils.R")) && dirname(d) != d) d <- dirname(d)
    if (!file.exists(file.path(d, "R", "00_utils.R")))
      stop("not inside an EdgeScreener checkout: no R/00_utils.R at or above ",
           getwd(), call. = FALSE)
    source(file.path(d, "R", "00_utils.R"))
  })
  for (m in c("01_fundamentals.R", "02_momentum.R", "02b_polygon.R",
              "03_data.R", "04_master_score.R"))
    source(repo_file("R", m))

  run_all()
} else if (interactive()) {
  message("SOURCED_BY_MASTER is set in this session, so R/05_run_all.R only ",
          "defined run_all(). Call run_all() to run the pipeline.")
}
