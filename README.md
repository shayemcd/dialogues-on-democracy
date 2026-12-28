# Dialogues on Democracy: Belief-Tailored AI Conversations Reduce Inaccurate Election Denial Beliefs

Code, de-identified data and survey instruments for the paper.

- **Authors:** Shaye-Ann M. Hopkins, Thomas H. Costello, Gordon Pennycook, David G. Rand
- **Preprint:** Hopkins, S., Costello, T., Pennycook, G., & Rand, D. (2026). Research Square. https://doi.org/10.21203/rs.3.rs-8663921/v1
- **Data and code:** Hopkins, S.-A. M., Costello, T. H., Pennycook, G., & Rand, D. G. (2026). Dialogues on Democracy: Belief-Tailored AI Conversations Reduce Inaccurate Election Denial Beliefs (Version v1) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25724510
- **Preregistrations:** [Study 1](https://osf.io/rq3fm/overview), [Study 2](https://osf.io/pgdzw/overview)
- **Conversation explorer:** [Shiny app](https://shaye-hopkins.shinyapps.io/ai-election-convos/)
- **License:** code MIT; data, surveys, documentation and figures CC BY 4.0 (see [LICENSE](LICENSE)).

## Replicate

1. Install **R 4.5.x** (run on 4.5.1) and open R in the repository root.
2. Run `source("scripts/run_all.R")`.
3. Model output lands in `results/` and figures in `figures/`.

The first run installs the packages (allow 10 to 30 minutes); the analysis itself then takes about 6 minutes.
Every script can also be run on its own.

**Package versions** are fixed to the CRAN snapshot of 2026-04-22 with [groundhog](https://groundhogr.com), set in
[`R/packages.R`](R/packages.R). Packages go to `~/R_groundhog`, not your usual library. `cleanresults` (regression tables) is installed from GitHub at a fixed commit and
`attrition` (Lee bounds, released after the snapshot) from CRAN at a fixed version. If the pinned install fails (usually a missing compiler) the scripts warn and use the versions
you already have. On R 4.6 or later, groundhog refuses this date: set `use_groundhog <- FALSE` in `R/packages.R` instead.

**Optional steps.** `run_all.R` runs the default group. Add groups to `include` at its top: `"slow"` (Bayesian models, about 8 minutes),
`"llm"` (GPT coding; needs `OPENAI_API_KEY`; the coded output is already in `data/`) and
`"raw"` (rebuilds `data/clean_dfs.RData` from the shareable raw data). `scripts/02d_bertopic.py` runs separately in Python 3.9+.

**Re-coding with another model.** `02_llm_coding.R` also works with any OpenAI-compatible server (for example a local vLLM or Ollama endpoint).
Set `OPENAI_BASE_URL`, `LLM_MODEL` and `LLM_TAG`; outputs are then written to `data/llm_coding/*_<tag>.*` and the GPT-4o files are not touched.
`LLM_PROMPTS=scripts/02_llm_coding_prompts_reworded.R` swaps in reworded prompts (the same items, scales and output format in other words)
to test whether the codes depend on the wording. `02e_compare_local_coding.R` uses every re-coding in `data/llm_coding/` (or those listed in `LLM_TAG`,
comma-separated). It reports how each coder uses the 0 to 10 scale on every item (`figures/supplement/fig-score-distributions.svg`), how reliable each code is across coders and
prompt wordings (Krippendorff's alpha), whether the main effects and strategy models change with each coder's codes
(`figures/supplement/fig-strategy-quality-coders.svg`), and each model's agreement with GPT-4o (precision,
recall, F1, alpha, MAE), with the exact model versions, settings and prompts. Agreement between models is reliability, not accuracy.
Qwen2.5-7B, much smaller than the others, is left out of the headline reliability, the figures and the all-coder average (decided after seeing its results); its codes and comparisons are still reported.
It writes `results/local_vs_gpt_coding.csv`; `rmarkdown::render("scripts/02e_compare_local_coding.R")` gives the same as a report
(`scripts/02e_compare_local_coding.html`).

## What is here

```
scripts/    analysis scripts in order, run_all.R, Shiny app
R/          packages.R (package versions), setup.R (data, reference levels, colours, outcome vectors)
data/       de-identified analysis data (see data/README.md)
results/    saved model output
figures/    figures named by their Quarto label
surveys/    Qualtrics .qsf files and printed copies of both surveys
```

| Script                                                               | What it does                                                                                                                      |
| -------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------- |
| `01_cleaning.Rmd`                                                  | Cleans the raw data, applies exclusions, builds analysis variables, removes identifiers                                           |
| `02_llm_coding.R`, `02d_bertopic.py`                             | GPT coding of themes, strategies and nuance; BERTopic model                                                                       |
| `02e_compare_local_coding.R`, `02_llm_coding_prompts_reworded.R` | Re-coding with other models and reworded prompts: reliability of the codes, whether the conclusions change, agreement with GPT-4o |
| `03a_method_descriptives.R`, `03b_method_checks.Rmd`             | Sample descriptives, attrition, speeders, evidence counts, power                                                                  |
| `04_measures.Rmd`                                                  | Factor analysis, correlations and reliability of the denialism measures                                                           |
| `05_main_results.Rmd`                                              | Effects by condition (HC1 robust SEs), sensitivity models, voting, Lee bounds                                                     |
| `05b_effects_bayesian.R`                                           | Bayesian censored (Tobit) regressions                                                                                             |
| `06_results_belief_level.Rmd`                                      | Effects by baseline conviction: interactions, GAMs, quantile regression, die-hards, leaving the ceiling; builds Figure 2          |
| `07_results_themes.Rmd`                                            | Claim themes and effects by theme; sentiment across conversation rounds                                                           |
| `08_results_strategies.Rmd`                                        | Persuasion strategies and argument quality, net of one another                                                                    |

Run `05` before `06`: Figure 2 panel a is built in `05` and saved to `results/fig_effects.rds`.
Seeds are set where results are stochastic (`set.seed(42)` in `04` and `06`; fixed seeds in `05` and `05b`).
`05b` reproduces exactly on the same machine and software; other platforms or Stan versions can shift the Bayesian estimates in the second decimal.

## Data and variables

Samples, outcomes, and conditions are described in [`data/README.md`](data/README.md).
