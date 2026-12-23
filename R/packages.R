# Package versions for every script (sourced by R/setup.R and by the scripts that do not use it).
#
# load_packages() attaches the packages you name, installing them first if needed, at the versions of one CRAN
# snapshot (groundhog, https://groundhogr.com), so results do not depend on the day you run the scripts.
# They are installed into ~/R_groundhog, not your usual library. The first run takes 10 to 30 minutes.
# groundhog needs the R version that was current at the snapshot date: R 4.5.x for the date below.
#
# A few packages have no ready-made binary for the snapshot, so groundhog compiles them (macOS needs Xcode command
# line tools and gfortran; Windows needs Rtools). If an install fails, the scripts warn and carry on with the versions
# you already have installed. Set use_groundhog <- FALSE to skip groundhog altogether (any R version).

use_groundhog <- TRUE
snapshot_date <- "2026-04-22"

# Packages that are not on CRAN, installed once at a fixed commit
github_pkgs <- c(cleanresults = "shayemcd/clean-results@89ceea2373b03d8633c9867fc0e38e8a847a75bd",
                 chatlogr     = "hauselin/chatlogr@ad12171ccc3494896ecc4c6f47404117260406d7")
# CRAN packages released after the snapshot date, which groundhog cannot install, so they go in at a fixed version
late_cran_pkgs <- c(attrition = "1.0.0")
github_lib <- file.path(path.expand("~"), "R_groundhog", "github_packages")

load_packages <- function(pkgs) {
  gh <- intersect(pkgs, names(github_pkgs))
  late <- intersect(pkgs, names(late_cran_pkgs))
  cran <- setdiff(pkgs, c(gh, late))
  lib <- if (use_groundhog) github_lib else .libPaths()[1]

  for (p in gh) {
    ref <- sub(".*@", "", github_pkgs[[p]])
    have <- if (file.exists(file.path(lib, p))) unlist(utils::packageDescription(p, lib.loc = lib)[c("RemoteRef", "RemoteSha")])
    if (!any(have == ref)) {   # not installed yet, or installed at another version
      dir.create(lib, showWarnings = FALSE, recursive = TRUE)
      if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
      remotes::install_github(github_pkgs[[p]], lib = lib, dependencies = FALSE, upgrade = "never", force = TRUE, quiet = TRUE)
    }
  }

  for (p in late) {
    have <- if (file.exists(file.path(lib, p))) utils::packageDescription(p, lib.loc = lib)$Version
    if (!identical(have, late_cran_pkgs[[p]])) {
      dir.create(lib, showWarnings = FALSE, recursive = TRUE)
      if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
      remotes::install_version(p, late_cran_pkgs[[p]], lib = lib, repos = "https://cloud.r-project.org", dependencies = FALSE, upgrade = "never", quiet = TRUE)
    }
  }

  pinned <- FALSE
  if (use_groundhog) {
    if (!requireNamespace("groundhog", quietly = TRUE)) install.packages("groundhog")
    # A failed groundhog install aborts R and cannot be caught, so install in a separate R process first
    code <- sprintf('groundhog::groundhog.library(%s, "%s")', paste(deparse(cran), collapse = ""), snapshot_date)
    pinned <- system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(code))) == 0
    if (pinned) groundhog::groundhog.library(cran, snapshot_date)
    else warning("Could not install the packages at the ", snapshot_date, " snapshot (see the groundhog messages above). ",
                 "Using the versions installed on this machine instead; results may differ slightly.", call. = FALSE)
  }
  if (!pinned) {
    if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
    pacman::p_load(char = cran)
  }

  for (p in c(gh, late)) library(p, character.only = TRUE, lib.loc = lib)
}
