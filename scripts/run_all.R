# Runs the analysis scripts in order, each in its own R session.
#   source("scripts/run_all.R")        # from the repository root (or source("run_all.R") from scripts/)
#
# `include` chooses which groups of steps run. The default group "" takes about 6 minutes once packages are installed.
#   "slow"  Bayesian models (about 8 minutes)
#   "llm"   GPT coding of themes, strategies and nuance (needs OPENAI_API_KEY; the coded output is already in data/)
#   "raw"   01_cleaning.Rmd: rebuilds data/clean_dfs.RData from the shareable raw data
# The BERTopic script (02d_bertopic.py) is run separately with Python.
include <- c("")

steps <- c(
  "01_cleaning.Rmd"                = "raw",
  "02_llm_coding.R"                = "llm",
  "03a_method_descriptives.R"      = "",      # sample descriptives, attrition (results/descriptives.rds)
  "03b_method_checks.Rmd"          = "",      # attrition tests, speeders, evidence counts, power
  "04_measures.Rmd"                = "",      # factor analysis, correlations, reliability
  "05_main_results.Rmd"            = "",      # effects by condition, sensitivity models (results/models_effects.rds, results/fig_effects.rds)
  "figure_2a_all_conditions.R"     = "",      # Figure 2 panel a: adjusted change by condition, Tukey brackets (results/fig_2a.rds)
  "05b_effects_bayesian.R"         = "slow",  # Bayesian censored models
  "06_results_belief_level.Rmd"    = "",      # effects by baseline conviction; builds fig-main-results.png, so needs 05 and figure_2a first
  "07_results_themes.Rmd"          = "",      # claim themes, sentiment (fig-themes)
  "08_results_strategies.Rmd"      = "",      # persuasion strategies (fig-strategy-quality-significant)
  "99_check_manuscript_numbers.R"  = ""       # author's check of numbers typed in the manuscript; skipped if not in the repository
)
optional <- "99_check_manuscript_numbers.R"

scripts_dir <- local({
  d <- getwd()
  if (file.exists(file.path(d, "scripts", "run_all.R"))) file.path(d, "scripts") else d
})
stopifnot(file.exists(file.path(scripts_dir, "run_all.R")))
owd <- setwd(scripts_dir)
tryCatch({
  for (f in names(steps)[steps %in% include]) {
    if (!file.exists(f)) {
      if (f %in% optional) { message("== Skipping ", f, " (not in repository)"); next }
      stop(f, " not found: update the names in run_all.R")
    }
    message("== ", f, " (", format(Sys.time(), "%H:%M:%S"), ")")
    expr <- if (grepl("\\.Rmd$", f)) sprintf("rmarkdown::render('%s', quiet = TRUE)", f) else sprintf("source('%s')", f)
    status <- system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(expr)), stdout = FALSE)
    if (status != 0) stop(f, " failed (exit status ", status, ")")
  }
  message("Done.")
}, finally = setwd(owd))
