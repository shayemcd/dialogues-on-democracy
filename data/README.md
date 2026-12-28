# Data: Dialogues on Democracy

De-identified, analysis-ready data for Study 1 and Study 2. `raw/original_dfs_shareable.RData` (identifiers, network metadata and
unreviewed text removed) lets you rebuild everything from `scripts/01_cleaning.Rmd`; the original Qualtrics exports are not shared.

## Files

| File                                                                                                                                                                                        | Contents                                                                                                                                                                                                                                                                                                              | Made by                                                                                        |
| ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------- |
| `clean_dfs.RData`                                                                                                                                                                           | `df_all` (all survey records), `df_trim` / `df_trim_2` (after screening and baseline exclusions), analytic samples `df_consp` (Study 1, *n* = 1,215), `df_consp_2` (Study 2, *n* = 633) and `df_both` (*N* = 1,848)                                                                                                   | `01_cleaning.Rmd`                                                                              |
| `df_convosfin.xlsx`                                                                                                                                                                         | All 1,655 completed conversations with GPT-coded claim themes (`ConspiracyTheme_*`) and evidence counts (`EvidenceFreq`)                                                                                                                                                                                              | `02_llm_coding.R`                                                                              |
| `llm_coding/df_strategy_coded.RData`, `llm_coding/df_strategy_coded_checkpoint.rds`, `llm_coding/df_nuance_clearclaim_checkpoint.rds`                                                       | GPT codes of each conversation turn (persuasion strategies, argument quality, nuance)                                                                                                                                                                                                                                 | `02_llm_coding.R`, `08_results_strategies.Rmd`                                                 |
| `threat_all_statement_nlp.xlsx`                                                                                                                                                             | NLP classification of participants' initial statements (conspiracy or not, topic, tone, threat)                                                                                                                                                                                                                       | read by `01_cleaning.Rmd`                                                                      |
| `llm_coding/df_convosfin_<tag>.xlsx`, `llm_coding/df_strategy_coded_checkpoint_<tag>.rds`, `llm_coding/df_nuance_clearclaim_checkpoint_<tag>.rds`, `llm_coding/conspiracy_filter_<tag>.rds` | The same codes from four open-weight models with the same prompts (`<tag>` = `qwen25` Qwen2.5-7B-Instruct, `phi4` phi-4, `mistral24b` Mistral-Small-24B-Instruct-2501, `qwen38` Qwen3.8-27B-FP8), and from Mistral-Small-24B with reworded prompts (`mistral24b_reworded`), for the reliability and robustness checks | `02_llm_coding.R` with `LLM_TAG` (and `LLM_PROMPTS`); compared in `02e_compare_local_coding.R` |
| `llm_coding/local_coding_runs.csv`                                                                                                                                                          | How each local re-coding was made: model, Hugging Face revision, quantization, server settings, temperature, seed, prompts, GPUs, repository commit                                                                                                                                                                   | `02_llm_coding.R` runs                                                                         |

## Samples

The analytic samples are participants who passed screening, whose open-ended claim was coded as an election conspiracy, and who met
the baseline exclusions: baseline 2020 Denialism > 25 (preregistered) and baseline Claim Certainty >= 50 (*n* = 35 excluded; not
preregistered). The preregistered 10-minute completion-time exclusion is not applied. Sensitivity models with and without these exclusions are in `05_main_results.Rmd`.

## Conditions

- `Condition` (analysis condition): `Belief-Tailored`, `Belief & Values-Tailored` (Study 1 only), `Adversarial Dialogue`. Study 2's cats-and-dogs arm is pooled into `Adversarial Dialogue`.
- `ConditionRaw` (randomized arm): `Belief-Tailored`, `Belief & Values-Tailored` (Study 1 only), `Adversarial Dialogue`, `Control` (cats and dogs conversation; Study 2 only). Used for attrition checks and the by-arm supplement tables.
- `ConditionTreat`: 1 = a tailored conversation, 0 = adversarial dialogue or cats and dogs.
- `ConditionChat`: `Chat` or `Qualtrics` interface (the Qualtrics interface appears in Study 1 only).
- Study 2 survey-flow error: participants randomized to cats and dogs (`Control`) were exposed to the adversarial chat first and then the cats-and-dogs chat. 7 finished `Control` records hold the adversarial prompt in `chathistory1:4`. `Control` is therefore not a non-election conversation baseline. The second chat overwrites the first in the stored chat fields, so the stored prompt and model of 50 `Control` participants (18 analytic, none finished) are adversarial, and 18 more have an adversarial transcript under the cats-and-dogs prompt. Because both Study 2 comparison arms received the adversarial dialogue, the analysis pools them (`Condition`); in the analytic sample the two arms do not differ on any outcome.

## Conversations without an AI reply

In 36 Study 1 conversations on the Qualtrics interface the first AI reply (`GPTResponse_1`) is the placeholder `0`: the participant's
browser request to OpenAI failed and the survey stored the HTTP status (0 = no response). None of these participants finished. 11 of
them are in `df_both` (7 Belief & Values-Tailored, 3 Belief-Tailored, 1 Adversarial Dialogue). They have no post-chat outcomes, so they
drop out of every model and are not in `df_convosfin.xlsx`.

## Outcomes

Eight aggregate outcomes (`dvs_post` in `R/setup.R`; Table S1 in the paper). All run 0 to 100 unless noted.

| Outcome                        | Post variable       | Measure                                                                                    |
| ------------------------------ | ------------------- | ------------------------------------------------------------------------------------------ |
| 2020 Denialism (primary)       | `ER0Norm_Post`    | Likelihood that fraud changed the 2020 result (Hopkins et al., 2025)                       |
| Claim Certainty                | `Sureness_Post_1` | Confidence that the participant's own stated claim is true (Costello et al., 2024)         |
| General Denialism              | `ER1_Post`        | How often three illegal practices occur in US elections (1 to 4; Udani et al., 2018)       |
| Specific Denialism             | `ER2_Post`        | Agreement with three 2020/2024 election-integrity statements (1 to 5; Tappin et al., 2023) |
| 2020 Denialism (aggregate)     | `ER2020_Post`     | Mean of the primary item and the two 2020 items of Specific Denialism                      |
| 2024 Denialism                 | `ER2024_Post`     | "Votes will be counted fairly in 2024", reverse-coded (1 to 5)                             |
| Election Denialism (aggregate) | `ER_Post`         | Mean of normalized General and Specific Denialism                                          |
| Affective Polarization         | `AffPol_Post`     | In-party minus out-party feeling thermometer (-100 to 100)                                 |

Each outcome has the same set of variants, named by suffix (baseline first):

- `*_Pre`: baseline. `*_Post`: post-intervention. `*_Diff`: post minus pre. `*_PercChange`: percent change from baseline.
- `*_Pre_center`: baseline centered within study. `*_Post_std`: z-scored with the mean and SD of the analytic sample (`df_both`).
- `*_Post_itt`: post score with baseline carried forward for participants who dropped out.
- Die-hards: `CCDieHard` and `Den2020DieHard` flag participants at the scale maximum (100) at baseline (33% of the sample for Claim Certainty).
