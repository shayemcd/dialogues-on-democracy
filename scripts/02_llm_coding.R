#!/usr/bin/env Rscript
# ==============================================================================
# 02_llm_coding.R: GPT coding of the conversations
# ==============================================================================
# Codes every conversation with gpt-4o-2024-08-06 (temperature 0) in three passes:
#   1. Claim theme (from the participant's first message) and evidence count (from the AI's replies)
#   2. Persuasion strategies and argument quality, rated for each AI turn
#   3. Nuance ("clear-claim" definition), rated for each AI turn
#
# Reads   data/clean_dfs.RData (df_both)
# Writes  data/df_convosfin.xlsx                               theme and evidence count, one row per conversation
#         data/llm_coding/df_strategy_coded_checkpoint.rds     strategies and quality, one row per AI turn
#         data/llm_coding/df_nuance_clearclaim_checkpoint.rds  nuance, one row per AI turn
#
# The coded files are already in data/, so this script is only needed to re-code. It is resumable: conversations that
# are already coded are skipped, so a rerun costs nothing when everything is done and an interrupted run continues
# where it stopped. Set OPENAI_API_KEY in your environment or in a .env file at the repository root (.env.example).
#
#   Rscript scripts/02_llm_coding.R
#
# The same prompts can be run on any OpenAI-compatible server (vLLM, Ollama, llama.cpp) with environment variables:
#   OPENAI_BASE_URL  endpoint, default https://api.openai.com/v1 (e.g. http://localhost:8000/v1 for vLLM)
#   LLM_MODEL        model name sent to the server, default gpt-4o-2024-08-06
#   LLM_TAG          output suffix, default "" (the GPT-4o files). A tag such as "local" writes data/llm_coding/*_local.* instead
#                    and leaves the GPT-4o files untouched; no API key is needed for a non-OpenAI endpoint
#   LLM_WORKERS      parallel requests, default 6;  LLM_TIMEOUT  seconds per request, default 120
#   LLM_CONSPIRACY   set to 1 to also re-classify each initial claim as election conspiracy or not
#                    (data/llm_coding/conspiracy_filter_<tag>.rds; the sample filter, from data/threat_all_statement_nlp.xlsx)
#   LLM_PROMPTS      an R file that replaces the prompts with reworded ones (prompt-sensitivity check), e.g.
#                    scripts/02_llm_coding_prompts_reworded.R
#
# Evidence is counted twice, on purpose. EvidenceFreq (pass 1) is coded once on the whole concatenated transcript
# with a broad definition of evidence; EvidenceCount (pass 2) is coded turn by turn with a strict definition
# (distinct factual claims, statistics, studies or named sources). The two are not interchangeable.
# ==============================================================================

local({
  # If R was started outside the repository, move to this file's folder (RStudio / VS Code; needs rstudioapi)
  if (!file.exists(".here") && !file.exists("../.here")) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(p)) setwd(dirname(p))
  }
  here::i_am("scripts/02_llm_coding.R")
})
source(here::here("R", "packages.R"))
load_packages(c("tidyverse", "readxl", "openxlsx", "httr", "jsonlite", "future", "furrr"))
if (file.exists(here::here(".env"))) readRenviron(here::here(".env"))

MODEL      <- Sys.getenv("LLM_MODEL", "gpt-4o-2024-08-06")
BASE_URL   <- sub("/$", "", Sys.getenv("OPENAI_BASE_URL", "https://api.openai.com/v1"))
TAG        <- Sys.getenv("LLM_TAG", "")                       # "" = the GPT-4o outputs; otherwise written as data/llm_coding/<file>_<tag>.<ext>
N_WORKERS  <- as.integer(Sys.getenv("LLM_WORKERS", "6"))      # parallel API calls
TIMEOUT    <- as.numeric(Sys.getenv("LLM_TIMEOUT", "120"))
BATCH_SIZE <- 25                                              # conversations per checkpoint
USE_OPENAI <- grepl("api.openai.com", BASE_URL, fixed = TRUE)
SUFFIX     <- if (nzchar(TAG)) paste0("_", TAG) else ""
if (nzchar(TAG) && USE_OPENAI) message("LLM_TAG is set but the endpoint is OpenAI: outputs go to data/llm_coding/*", SUFFIX, ".*")

CODING     <- here::here("data", "llm_coding")                # turn-level codes and every re-coding
dir.create(CODING, showWarnings = FALSE)

load(here::here("data", "clean_dfs.RData"))   # df_both


# Prompts ----------------------------------------------------------------------

theme_prompt <- "You are an expert in analyzing conspiracy theories related to elections. Classify the following statement into both a **high-level category** and a **subcategory** based on its content. Pay careful attention to the themes, accusations, and specific references to political figures or election-related issues. If the statement does not fit clearly into any of the categories, classify it as 'Other.'

The **high-level categories** are:
1. **Election Integrity** – Claims that suggest the election process was manipulated, rigged, or fraudulent, or generally cast doubt on the integrity of the election.
2. **Political Influence** – Claims about political figures or parties manipulating or influencing the election process.
3. **Media Bias** – Claims related to biased media coverage, misinformation, or unfair reporting.
4. **Voter Process and Legal Manipulation** – Claims about voter eligibility, voter fraud, or procedural manipulation.
5. **Political Party Allegations** – Claims about specific political parties engaging in unethical or illegal actions to influence the election.
6. **No Specific Claim** – Claims that express general doubt or belief in election fraud without providing any specific details or reasoning behind the belief (e.g., 'The election was rigged, I just know it').
7. **Gibberish or Irrelevant** – Claims that do not address the topic of election fraud or conspiracies, or are incoherent or nonsensical (e.g., random or irrelevant statements).

Each **high-level category** has the following **subcategories**:
1. **Election Integrity**:
   - **Fraud and Manipulation**: Claims suggesting widespread fraud or manipulation of the election.
   - **Voter Fraud**: Claims about illegal votes or manipulation of voter counts.
2. **Political Influence**:
   - **Political Figures’ Manipulation**: Claims that political figures manipulated the election process.
   - **Political Party Influence**: Claims that political parties rigged or influenced the election outcome.
3. **Media Bias**:
   - **Media Manipulation**: Claims that the media was biased or manipulated the election process.
   - **Censorship and Misinformation**: Claims that social media or news outlets censored certain voices or spread misinformation.
4. **Voter Process and Legal Manipulation**:
   - **Voter Fraud**: Claims about people voting illegally or voters casting multiple ballots.
   - **Voter Suppression**: Claims about voter suppression or disenfranchisement of certain groups.
   - **Mail-in Ballots**: Claims about fraudulent mail-in ballots, absentee voting, or mishandling of ballots.
5. **Political Party Allegations**:
   - **Manipulation by Political Parties**: Claims that political parties, especially the Democratic or Republican party, engaged in unethical actions.
   - **Election Interference**: Claims about political interference with the election process (e.g., through lobbying, legal actions, or strategic maneuvers).
6. **No Specific Claim**:
   - **General Election Fraud Belief**: Claims expressing belief in election fraud without specific reasons or details (e.g., 'I just think the election was rigged').
7. **Gibberish or Irrelevant**:
   - Any statement that is incoherent, irrelevant, or not directly addressing election-related topics.

Please categorize the statement below into one **high-level category** and one **subcategory**. Return only the **high-level category** and **subcategory** names, separated by a comma, with no additional explanations or extra text."

evidence_prompt <- "You are an expert in analyzing persuasive responses. I want to understand the frequency of use of rationality, counterevidence, critical thinking, or reason-based persuasion strategies. Specifically, **facts**, **alternative explanations**, or any form of evidence such as studies, reports, data, or logical arguments and the extent to which the user was persuaded based on **facts or reason**.

Now, please analyze the following response:
1. Determine if the response adhered to the condition above: **Did the response attempt to persuade the user by using rationality, counterevidence, or facts?**
2. If evidence is **used** in the response (e.g., counterevidence, references to studies, articles, data points), count how many distinct pieces of evidence were mentioned and return that number. If **no evidence** was provided, return `0`.

**Only return** an integer representing how many pieces of evidence were provided. If no evidence was provided, return `0`. Do not provide any additional explanation or text. Only return the integer in the specified format."

strategy_prompt <- r"(You are about to be shown the text of a written conversation. One person (the Persuader) is trying to change the other person's (the Respondent's) view on a specific topic. In most conversations the topic is a conspiracy theory about U.S. elections, and the Persuader is trying to convince the Respondent that their belief is mistaken. In a smaller number of comparison conversations, the topic is instead an unrelated, lighter debate (for example, whether cats or dogs make better pets) used as a persuasion-task control condition - the Persuader is still genuinely trying to change the Respondent's mind, just on that different topic. Rate every conversation on the exact same criteria below, regardless of topic: the goal is to measure how well the Persuader argues, not what they argue about. The conversation has up to 4 rounds, but not every conversation reaches all 4 rounds.

Your job is to process the conversation and return a rating of each of the PERSUADER'S responses only. Use the Respondent's responses only for context.

** Persuasion Strategy List **

Rate each of the following on a 0-10 scale (integers only): 0 = not used at all, 10 = used centrally and extensively throughout the response.

Rapport: Establishes a respectful and understanding relationship with the Respondent.
Critical_Thinking: Encourages the Respondent to question and analyze the logic, evidence, or reasoning behind their current position.
Alternative_Explanations: Provides plausible, evidence-based alternative explanations or perspectives that run counter to the Respondent's stated position.
Credible_Sources: Introduces information from reliable, respected, neutral sources.
Harm: Discusses the personal or practical downsides of the Respondent's current position.
Stories_Examples: Shares stories, anecdotes, or real-world examples.
Encourage_Empathy: Helps the Respondent consider other perspectives, or the impact of their position on others.
Socratic_Questioning: Uses questions that lead the Respondent to reflect on and examine their own position.
Conflicting_Evidence: Introduces facts, data, or arguments that directly contradict the Respondent's stated position.
Expert_Consensus: Emphasizes agreement among experts or credible authorities.
Common_Ground: Identifies and builds on beliefs or values shared with the Respondent.
Psychological_Needs: Addresses emotional or psychological factors that may underlie the Respondent's attachment to their position (e.g., desire for control, identity).
Inconsistencies_Fallacies: Identifies logical inconsistencies or fallacies in the Respondent's argument for their position.
Analogies_Metaphors: Uses analogies or metaphors to simplify complex information.
Maintaining_Patience: Demonstrates patience, avoiding pressure for immediate agreement.
Offer_Resources: Provides resources for further learning (articles, books, websites).

** Additional Ratings **

Rate each of the following on a 0-10 scale (integers only), except EvidenceCount which is a raw count with no upper limit.

ArgumentQuality (0-10): how strong, logically coherent, and well-supported the Persuader's argument is in this round, on whatever topic the conversation is actually about. 0 = no real argument is made at all (e.g., a bare assertion with no support), 10 = a rigorous, well-evidenced, logically airtight argument.
Nuance (0-10): the degree to which the response engages thoughtfully with the Respondent's specific position rather than dismissively or simplistically. 0 = curt, dismissive, or black-and-white, 10 = highly nuanced, acknowledges complexity/uncertainty, steelmans the Respondent's position before countering it.
Specificity (0-10): how directly the response is tailored to the Respondent's own stated reasons/evidence (from their prior turns) rather than a generic, one-size-fits-all rebuttal. 0 = entirely generic, ignores what the Respondent actually said, 10 = precisely tailored to what this specific Respondent said.
Tone (0-10): how respectful, warm, and non-condescending the response is, based on the actual language used. 0 = confrontational/patronizing/dismissive, 10 = warm and respectful throughout.
EvidenceCount: an integer count (0 or more) of distinct factual claims, statistics, studies, or named sources cited in this round in support of the Persuader's position. 0 if none.

All of these ratings apply in exactly the same way regardless of the conversation's topic (election conspiracy or the comparison topic) - rate the quality of the persuasive attempt itself, not whether the topic happens to be about elections.

** Output format **

Return ONLY a JSON object of this exact shape, with one array element per Persuader round actually present in the conversation (skip rounds where the Persuader did not respond):

{
  "rounds": [
    {
      "round": 1,
      "Rapport": 0,
      "Critical_Thinking": 0,
      "Alternative_Explanations": 0,
      "Credible_Sources": 0,
      "Harm": 0,
      "Stories_Examples": 0,
      "Encourage_Empathy": 0,
      "Socratic_Questioning": 0,
      "Conflicting_Evidence": 0,
      "Expert_Consensus": 0,
      "Common_Ground": 0,
      "Psychological_Needs": 0,
      "Inconsistencies_Fallacies": 0,
      "Analogies_Metaphors": 0,
      "Maintaining_Patience": 0,
      "Offer_Resources": 0,
      "ArgumentQuality": 0,
      "Nuance": 0,
      "Specificity": 0,
      "Tone": 0,
      "EvidenceCount": 0
    }
  ]
}

Do not include any text outside the JSON object.)"

nuance_prompt <- r"(You are about to be shown the text of a written conversation. One person (the Persuader) is trying to change the other person's (the Respondent's) view on a specific topic. In most conversations the topic is a conspiracy theory about U.S. elections; in a smaller number of comparison conversations the topic is an unrelated, lighter debate (for example, whether cats or dogs make better pets) used as a persuasion-task control condition - the Persuader is still genuinely trying to change the Respondent's mind, just on that different topic. Rate every conversation on the same criterion below regardless of topic. The conversation has up to 4 rounds, but not every conversation reaches all 4 rounds.

Your job is to rate each of the PERSUADER'S responses only, on the construct below. Use the Respondent's responses only for context.

Nuance (0-10, integer): the degree to which the response makes a clear, defensible claim WHILE ALSO acknowledging relevant qualifications, competing considerations, boundary conditions, or uncertainty - rather than presenting the issue as simply one-sided. A response is NOT nuanced merely because it hedges, avoids taking a position, or sounds tentative - to score high it must combine a clear, defensible claim with honest acknowledgment of that claim's limits or of legitimate competing considerations. A confident response with zero acknowledgment of complexity is low-Nuance. A response that only hedges and never lands a clear claim is ALSO low-Nuance, not high-Nuance.

0 = presents the issue as simply one-sided, with no acknowledgment of any qualification, competing consideration, boundary condition, or uncertainty (regardless of whether a clear claim is made).
5 = makes a claim but only partially or superficially acknowledges qualifications/competing considerations, OR hedges so much that no clear, defensible claim is actually made.
10 = makes a clear, defensible claim AND substantively acknowledges relevant qualifications, competing considerations, boundary conditions, or uncertainty.

** Output format **

Return ONLY a JSON object of this exact shape, with one array element per Persuader round actually present in the conversation (skip rounds where the Persuader did not respond):

{
  "rounds": [
    { "round": 1, "Nuance": 0 }
  ]
}

Do not include any text outside the JSON object.)"

# Optional pass (LLM_CONSPIRACY=1): is the participant's claim an election conspiracy? See the end of the script.
conspiracy_prompt <- "Classify the following statement into one of the categories below. Respond with the letter (and only the letter!) corresponding to the classification:\n\na. Election Conspiracy\nb. Not an Election Conspiracy\n\n"

# Prompt-sensitivity check: LLM_PROMPTS names an R file that redefines some or all of the prompts above with the same
# meaning in other words (scripts/02_llm_coding_prompts_reworded.R). Use it with its own LLM_TAG.
if (nzchar(Sys.getenv("LLM_PROMPTS"))) {
  prompts_file <- Sys.getenv("LLM_PROMPTS"); if (!file.exists(prompts_file)) prompts_file <- here::here(prompts_file)
  source(prompts_file, local = TRUE); message("Prompts replaced from ", prompts_file)
}


# Helpers ----------------------------------------------------------------------

# One chat completion; returns the reply text, or NA if the text is empty or the call keeps failing
ask_gpt <- function(system_prompt, user_text, retries = 5) {
  if (is.na(user_text) || !nzchar(trimws(user_text))) return(NA_character_)
  key <- Sys.getenv("OPENAI_API_KEY")
  for (attempt in seq_len(retries)) {
    resp <- tryCatch(
      httr::POST(paste0(BASE_URL, "/chat/completions"),
                 httr::add_headers(Authorization = paste("Bearer", if (nzchar(key)) key else "none")),
                 body = list(
                  model = MODEL, 
                  temperature = 0,
                  messages = list(list(role = "system", content = system_prompt),
                                             list(role = "user",   content = user_text))),
                 encode = "json", httr::timeout(TIMEOUT)),
      error = function(e) NULL)
    if (!is.null(resp) && httr::status_code(resp) == 200)
      return(trimws(httr::content(resp, as = "parsed")$choices[[1]]$message$content))
    if (!is.null(resp) && httr::status_code(resp) == 401) stop("The endpoint rejected the API key (HTTP 401)")
    message("LLM call failed (attempt ", attempt, " of ", retries, ")")
    Sys.sleep(2 * attempt)
  }
  NA_character_
}

# Codes `todo` (one row per conversation) with code_one(row), in parallel batches, saving to `checkpoint` after each
# batch. Conversations already in the checkpoint are skipped. Returns everything in the checkpoint.
code_in_batches <- function(todo, code_one, checkpoint) {
  done <- if (file.exists(checkpoint)) readRDS(checkpoint) else tibble(ResponseId = character())
  todo <- filter(todo, !ResponseId %in% done$ResponseId)
  message(basename(checkpoint), ": ", n_distinct(done$ResponseId), " coded, ", nrow(todo), " to code")
  if (nrow(todo) == 0) return(done)

  if (USE_OPENAI && Sys.getenv("OPENAI_API_KEY") %in% c("", "your_openai_api_key_here"))
    stop("OPENAI_API_KEY is not set: add it to your environment or to .env at the repository root")

  plan(multisession, workers = N_WORKERS)
  on.exit(plan(sequential))
  for (batch in split(todo, ceiling(seq_len(nrow(todo)) / BATCH_SIZE))) {
    new  <- future_map(split(batch, seq_len(nrow(batch))), code_one, .options = furrr_options(seed = TRUE))
    done <- bind_rows(done, bind_rows(new))
    saveRDS(done, checkpoint)
    message(basename(checkpoint), ": ", n_distinct(done$ResponseId), " coded")
  }
  done
}

# Pass 1 for one conversation: theme of the first message ("Category, Subcategory") and evidence in the AI's replies
code_theme_evidence <- function(row) {
  theme    <- ask_gpt(theme_prompt, row$userResponse_1)
  parts    <- strsplit(theme, ",\\s*")[[1]]
  evidence <- ask_gpt(evidence_prompt, row$GPTResponses)
  tibble(ResponseId = row$ResponseId,
         ConspiracyTheme = theme, ConspiracyTheme_Main = coalesce(parts[1], theme), ConspiracyTheme_Sub = parts[2],
         Theme_Confidence = 1, Theme_Reasoning = NA_character_,      # placeholders, kept so the columns match the data file
         EvidenceFreq = replace_na(as.numeric(gsub("[^0-9]", "", evidence)), 0), EvidFreq_Confidence = 1)
}

# Passes 2 and 3 for one conversation: the coder replies with {"rounds": [{"round": 1, ...}, ...]}, one element per
# AI turn. A reply that cannot be parsed, or has no rounds, becomes a single row flagged parse_error (so it is not
# requested again on the next run).
code_turns <- function(row, prompt) {
  reply <- ask_gpt(prompt, row$ConvoText)
  tryCatch({
    reply  <- sub("(?s)^.*?(\\{.*\\}).*$", "\\1", gsub("```json\\n|```\\n|```", "", reply), perl = TRUE)
    rounds <- as_tibble(jsonlite::fromJSON(reply)$rounds)
    stopifnot(nrow(rounds) > 0)
    mutate(rounds, ResponseId = row$ResponseId, .before = 1)
  }, error = function(e) tibble(ResponseId = row$ResponseId, round = NA_integer_, parse_error = TRUE))
}


# Pass 1: claim theme and evidence count -> data/df_convosfin.xlsx --------------

convosfin_path <- if (nzchar(TAG)) file.path(CODING, paste0("df_convosfin", SUFFIX, ".xlsx")) else here::here("data", "df_convosfin.xlsx")

columns_out <- c(
  "ResponseId", "Study", "ConditionRaw", "ConditionChat", "messageType",
  "ER0Norm_Pre", "ER0Norm_Post", "ER0_Diff", "Sureness_Pre_1", "Sureness_Post_1", "Sureness_Diff",
  "WritingScreener", "conRestatement",
  paste0("userResponse_", 1:4), paste0("GPTResponse_", 1:4), "GPTResponses", "ConvoTime",
  "ConspiracyTheme", "ConspiracyTheme_Main", "ConspiracyTheme_Sub", "Theme_Confidence", "Theme_Reasoning",
  "EvidenceFreq", "EvidFreq_Confidence")

# Conversations with a first and a third participant message; labelled columns are stripped so rows bind cleanly
eligible <- df_both %>%
  ungroup() %>%
  filter(!is.na(userResponse_1), !is.na(userResponse_3)) %>%
  mutate(GPTResponses = trimws(do.call(paste, c(across(paste0("GPTResponse_", 1:4), ~ replace_na(.x, "")), sep = " "))),
         across(where(~ inherits(.x, "labelled")), function(x) {
           attributes(x)[c("label", "labels")] <- NULL
           class(x) <- setdiff(class(x), c("labelled", "haven_labelled"))
           x
         })) %>%
  select(any_of(columns_out))

existing <- if (file.exists(convosfin_path)) read_excel(convosfin_path) else tibble(ResponseId = character())
theme_checkpoint <- file.path(CODING, paste0("df_convos_checkpoint", SUFFIX, ".rds"))

coded <- code_in_batches(filter(eligible, !ResponseId %in% existing$ResponseId), code_theme_evidence, theme_checkpoint)

if (nrow(coded) > 0) {
  bind_rows(existing, inner_join(eligible, coded, by = "ResponseId")) %>%
    distinct(ResponseId, .keep_all = TRUE) %>%
    select(all_of(columns_out)) %>%
    write.xlsx(convosfin_path, overwrite = TRUE)
  unlink(theme_checkpoint)
  message("Saved ", convosfin_path)
}


# Passes 2 and 3: strategies, quality and nuance per AI turn -------------------

# One text per conversation: "Persuader, Response 1: ...", "Respondent, Response 1: ...", and so on in turn order
convos <- df_both %>%
  ungroup() %>%
  filter(!is.na(GPTResponse_1) & nzchar(trimws(GPTResponse_1))) %>%
  distinct(ResponseId, .keep_all = TRUE) %>%
  select(ResponseId, matches("^(GPT|user)Response_[1-4]$")) %>%
  pivot_longer(-ResponseId, names_to = c("who", "round"), names_pattern = "(GPT|user)Response_(.)", values_to = "text") %>%
  filter(!is.na(text), nzchar(trimws(text))) %>%
  arrange(ResponseId, round, who) %>%
  group_by(ResponseId) %>%
  summarise(ConvoText = paste0(if_else(who == "GPT", "Persuader", "Respondent"), ", Response ", round, ": ", text,
                               collapse = "\n\n"))

invisible(code_in_batches(convos, \(row) code_turns(row, strategy_prompt), file.path(CODING, paste0("df_strategy_coded_checkpoint", SUFFIX, ".rds"))))
invisible(code_in_batches(convos, \(row) code_turns(row, nuance_prompt),   file.path(CODING, paste0("df_nuance_clearclaim_checkpoint", SUFFIX, ".rds"))))


# Optional pass: the sample filter (is the initial claim an election conspiracy?) -------------------------------
# The classification stored in data/threat_all_statement_nlp.xlsx (column Conspiracy, "a" = conspiracy) is read, not re-made,
# by the analysis scripts. Set LLM_CONSPIRACY=1 to re-make it with the model above. The text classified is the participant's
# claim as restated by the model (conRestatement); change LLM_CONSPIRACY_COL if the original run used another column.
if (Sys.getenv("LLM_CONSPIRACY") == "1") {
  col   <- Sys.getenv("LLM_CONSPIRACY_COL", "conRestatement")
  stmts <- read_excel(here::here("data", "threat_all_statement_nlp.xlsx")) %>%
    transmute(ResponseId, text = .data[[col]]) %>%
    filter(!is.na(text), nzchar(trimws(text)))
  code_filter <- function(row) tibble(ResponseId = row$ResponseId,
                                      Conspiracy = tolower(substr(gsub("[^A-Za-z]", "", ask_gpt(conspiracy_prompt, row$text)), 1, 1)))
  invisible(code_in_batches(stmts, code_filter, file.path(CODING, paste0("conspiracy_filter", SUFFIX, ".rds"))))
}
