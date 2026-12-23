# 03a_method_descriptives.R
# Supplement Tables (sample characteristics by study, by endorsed election-conspiracy status, and differential attrition by condition), plus the sample, attrition and conversation numbers quoted in the Method.

local({
  if (!file.exists(".here") && !file.exists("../.here")) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(p)) setwd(dirname(p))
  }
  here::i_am("scripts/03a_method_descriptives.R")
})
source(here::here("R", "packages.R"))
load_packages(c("tidyverse", "gtsummary"))

analysis_dir <- here::here()
load(file.path(analysis_dir, "data/clean_dfs.RData"))

# Baseline likelihood of voting: the same 0-100 item is Vote_1 in Study 1 and Vote_Pre_1 in Study 2; conservatism items reversed for display
add_vote_pre <- function(d) {
  d <- d %>% ungroup() %>% mutate(Vote_Pre = coalesce(as.numeric(Vote_1), as.numeric(Vote_Pre_1)))
  attr(d$Vote_Pre, "label") <- "Likelihood of Voting in 2024 (0-100) (Pre)"
  # The survey coded these 1 = very conservative ... 5 = very liberal; reverse so higher = more conservative, as the names say
  d <- d %>% mutate(EconomicConservatism = 6 - as.numeric(EconomicConservatism), SocialConservatism = 6 - as.numeric(SocialConservatism))
  attr(d$EconomicConservatism, "label") <- "Economic Conservatism (1-5, higher = more conservative)"
  attr(d$SocialConservatism, "label") <- "Social Conservatism (1-5, higher = more conservative)"
  d
}
df_both <- add_vote_pre(df_both)
df_all  <- add_vote_pre(df_all)



make_summary <- function(d, by) {
  d %>% ungroup() %>% droplevels() %>%
    tbl_summary(include = c(Age, Race, EducationCategory, GenderClean, religion,
                            AffPol_Pre, AffPol_Post, DemRep_C, EconomicConservatism, SocialConservatism,
                            VoteFor2020.clean, VoteMethod.text, Vote_Pre, Vote_Post_1, lean_bidentrump_Post_4),
                by = all_of(by),
                type = list(all_continuous() ~ "continuous2",
                            c(DemRep_C, religion, EconomicConservatism, SocialConservatism) ~ "continuous2"),
                statistic = list(all_continuous() ~ c("{mean} ({sd})", "{median} [{min},{max}]"),
                                 all_categorical() ~ "{n} ({p}%)"),
                digits = list(all_continuous() ~ 2, all_categorical() ~ 2)) %>%
    add_n() %>% add_overall() %>%
    # Fisher's exact test for the many-level vote variable needs a larger workspace than R's default
    add_p(pvalue_fun = ~ style_pvalue(.x, digits = 2),
          test.args = if (by == "Conspiracy") list(VoteFor2020.clean ~ list(workspace = 2e7)) else NULL)
}
slim <- function(tb, d, by) {
  d <- d %>% ungroup() %>% filter(!is.na(.data[[by]]))
  list(body = tb$table_body %>% select(any_of(c("variable", "var_label", "row_type", "label", "n", "stat_0", "stat_1", "stat_2", "p.value"))),
       overall_n = nrow(d), by_level = names(table(d[[by]])), by_n = as.integer(table(d[[by]])))
}

# A3: attrition (dropped out during the conversation / before the post-intervention measures) among participants in
# the analytic sample (df_both) who were randomized to a condition
df_rand <- df_both %>% ungroup() %>% filter(!is.na(ConditionChat), !is.na(ConditionRaw))
attrition <- df_rand %>%
  group_by(Study, ConditionChat, ConditionRaw) %>%
  summarise(n = n(), n_attrit = sum(AttritDurExp == 1, na.rm = TRUE), attrition_pct = mean(AttritDurExp == 1, na.rm = TRUE) * 100,
            .groups = "drop")

# Chi-squared tests of attrition by assignment (Method, "Attrition Rates"). Study 1: the six message x interface cells,
# then interface and message separately; Study 2: message condition.
chi <- function(x, y) { t <- suppressWarnings(chisq.test(table(x, y))); c(chisq = unname(t$statistic), df = unname(t$parameter), p = t$p.value) }
rand1 <- df_rand %>% filter(Study == 1) %>% droplevels()
rand2 <- df_rand %>% filter(Study == 2) %>% droplevels()
attrition_tests <- rbind(
  s1_cells     = chi(rand1$AttritDurExp, interaction(rand1$ConditionChat, rand1$ConditionRaw)),
  s1_interface = chi(rand1$AttritDurExp, rand1$ConditionChat),
  s1_message   = chi(rand1$AttritDurExp, rand1$ConditionRaw),
  s2_message   = chi(rand2$AttritDurExp, rand2$ConditionRaw))
attrition_tests

# AI-step failures (Study 1, Qualtrics interface): the AI step returned "0" instead of a reply. Everyone affected left
# before the post-intervention measures, so they count as attrition; the test repeats the six-cell test without them.
ai_fail <- rand1 %>% filter(trimws(GPTResponse_1) %in% "0")
no_fail <- anti_join(rand1, ai_fail, by = "ResponseId")
attrition_ai_fail <- list(
  by_cell  = count(ai_fail, ConditionChat, ConditionRaw),
  n_attrit = sum(ai_fail$AttritDurExp %in% 1),
  s1_cells_without = chi(no_fail$AttritDurExp, interaction(no_fail$ConditionChat, no_fail$ConditionRaw)))
attrition_ai_fail

# Sample sizes by message condition and by message x interface
cell_n <- df_both %>% ungroup() %>% count(Study, ConditionRaw, ConditionChat)

# Conversation length and length of the turns (Method, "LLM Conversation Intervention"). Length in minutes is per
# participant (ConvoTime, built in 01_cleaning.Rmd); words are per non-empty turn, GPT and participant turns of
# rounds 1-4, and the condition rows pool both speakers.
turns <- df_both %>% ungroup() %>%
  pivot_longer(cols = starts_with("userResponse") | starts_with("GPTResponse"), names_to = c("Speaker", "Round"),
               names_pattern = "(user|GPT)Response_(\\d)", values_to = "Text") %>%
  filter(as.numeric(Round) < 5, !is.na(Text), Text != "") %>%
  mutate(words = str_count(Text, "\\w+"))
conversation <- list(
  minutes_overall = mean(df_both$ConvoTime, na.rm = TRUE),
  minutes_by_condition = df_both %>% ungroup() %>% filter(!is.na(ConditionRaw)) %>%
    group_by(ConditionRaw) %>% summarise(minutes = mean(ConvoTime, na.rm = TRUE), .groups = "drop"),
  words_by_speaker = turns %>% group_by(Speaker) %>% summarise(words = mean(words), .groups = "drop"),
  words_by_condition = turns %>% filter(!is.na(ConditionRaw)) %>%
    group_by(ConditionRaw) %>% summarise(words = mean(words), .groups = "drop"))
turns


dir.create(file.path(analysis_dir, "results"), showWarnings = FALSE)
saveRDS(list(
  a1 = slim(make_summary(df_both, "Study"), df_both, "Study"),
  a2 = slim(make_summary(df_all, "Conspiracy"), df_all, "Conspiracy"),
  a3 = attrition,
  attrition_tests = attrition_tests, attrition_ai_fail = attrition_ai_fail, cell_n = cell_n, conversation = conversation
), file.path(analysis_dir, "results/descriptives.rds"))
cat("saved results/descriptives.rds\n")
