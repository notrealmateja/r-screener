# Shared setup. Every module guards its auto-run behind SOURCED_BY_MASTER, so
# set it in the global environment before sourcing anything — otherwise loading
# a module would kick off a live pipeline run.
assign("SOURCED_BY_MASTER", TRUE, envir = globalenv())

repo_root <- local({
  d <- normalizePath(".", mustWork = FALSE)
  while (!file.exists(file.path(d, "README.md")) && dirname(d) != d) d <- dirname(d)
  d
})

repo_path <- function(...) file.path(repo_root, ...)

# Source a file only if its library dependencies are present, so a partial local
# install skips the affected tests rather than erroring the whole suite.
have_pkgs <- function(...) all(vapply(c(...), requireNamespace, logical(1), quietly = TRUE))

# have_pkgs() says whether the dependencies are there; this names the ones that
# are not, so a skipped block reports what to install instead of a bare
# "skipped". Used as the reason argument of skip_if_not at the top of every
# block that needs optional packages.
missing_pkgs <- function(...) {
  p <- c(...)
  gone <- p[!vapply(p, requireNamespace, logical(1), quietly = TRUE)]
  if (!length(gone)) "" else paste("package(s) not installed:",
                                   paste(gone, collapse = ", "))
}

# Tracked trees the stray-output sweep in test-repo-hygiene.R leaves alone
# because daily-update.yml's commit step removes them. test-push-race.R runs
# that step to prove it still does, for as long as app/app/ is listed here.
# Both files read this, which is why it lives here; the reasoning is beside the
# sweep. Retiring the self-heal means emptying it: character(0).
SELF_HEALED_PREFIXES <- c("app/app/")
