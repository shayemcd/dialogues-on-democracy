#' ---
#' title: "Re-coding with other models: reliability of the codes and robustness of the conclusions"
#' author: "Shaye"
#' output:
#'   html_document:
#'     toc: true
#'     toc_float: true
#'     dev: pdf   # opened only for the setup chunk, which sets svglite (or png) for the figure; works without PNG/Cairo support
#' ---
#'
#' The paper's conversation codes come from GPT-4o (`02_llm_coding.R`). Here the same conversations are re-coded with
#' open-weight models using the same prompts, and once more with one of them using reworded prompts. The report answers
#' two questions:
#'
#' 1. **Reliability.** Do different coders, and different wordings of the prompts, give the same codes? Measured with
#'    Krippendorff's alpha across coders. By convention, alpha of at least .80 supports firm conclusions and .667 to .80
#'    tentative ones (Krippendorff, 2019, *Content Analysis*, 4th ed.).
#' 2. **Robustness.** Do the paper's conclusions stay the same when another coder's codes are used?
#'
#' **None of this measures accuracy.** Models trained on overlapping data can agree and still be wrong in the same way, and
#' GPT-4o is not the truth. Where a section compares each model with GPT-4o (precision, recall, F1), the figures are
#' agreement with GPT-4o; they become accuracy only against human codes.
#'
#' Qwen2.5-7B is much smaller than the other open-weight models and agrees poorly with GPT-4o. It is left out of the headline
#' reliability, the verdicts, the figures and the average of all coders (`SMALL` below), a choice made after seeing its
#' results. Its own results stay in the tables that compare each model with GPT-4o, in the strategy coefficients, and in
#' the reliability tables as alpha with it added.
#'
#' Usage, from the repository root:
#'
#'     Rscript scripts/02e_compare_local_coding.R                            # every re-coding found (data/llm_coding/*_<tag>.*)
#'     LLM_TAG=phi4,mistral24b Rscript scripts/02e_compare_local_coding.R    # only these tags
#'     Rscript -e 'rmarkdown::render("scripts/02e_compare_local_coding.R")'  # the same, as an HTML report
#'
#' Reads `data/llm_coding/df_strategy_coded_checkpoint*.rds`, `data/llm_coding/df_nuance_clearclaim_checkpoint*.rds`,
#' `data/df_convosfin.xlsx`, `data/llm_coding/df_convosfin_<tag>.xlsx`, `data/llm_coding/conspiracy_filter_<tag>.rds`,
#' `data/threat_all_statement_nlp.xlsx`, `data/clean_dfs.RData` and the prompts in
#' `scripts/02_llm_coding.R` and `scripts/02_llm_coding_prompts_reworded.R`. Writes `results/local_vs_gpt_coding.csv`
#' (one row per statistic: section, item, coder, statistic, value), `figures/supplement/fig-score-distributions.svg` and
#' `figures/supplement/fig-strategy-quality-coders.svg`, both also as .png for the manuscript.
#'
#' Notes on the data:
#'
#' * Turn codes are kept only for AI turns that exist (the AI's reply in that round has text). This drops the 11
#'   conversations whose only AI reply is the placeholder "0" (Study 1, Qualtrics chat version: the browser's request to
#'   OpenAI failed, and none of them finished, so none has outcomes) and any round a model returned that is not in the
#'   conversation. The 11 are not in `df_convosfin.xlsx` (themes, EvidenceFreq); they stay in the conspiracy filter, whose
#'   input is the participant's restated claim.
#' * `02_llm_coding.R` shows each round's AI reply before the participant message it answers. Every model saw the same
#'   order, so the comparison is like for like.

#+ setup, include = FALSE
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(readxl); library(ggplot2)})

# Coders: exact model versions, decoding settings and prompts ----------------------------------------------------------
# Every coder got the same requests: the prompt as the system message, the text to code as the user message, temperature 0
# and no other sampling parameter, one request per conversation and pass. GPT-4o was called through the OpenAI API without
# a seed; at temperature 0 its output is close to, but not exactly, deterministic. The open-weight models ran at a fixed
# Hugging Face revision on vLLM 0.8.3 (V0 engine; Qwen3.8-27B, which that version cannot load, on vLLM 0.35.0 with its
# thinking mode off), prefix caching off, --generation-config vllm so that none of the model's own sampling defaults apply,
# server seed 42, at most 4,096 new tokens; at temperature 0 they decode greedily.
# Prompts: scripts/02_llm_coding.R for every coder except the reworded-prompt run, which used
# scripts/02_llm_coding_prompts_reworded.R (same items, scales, categories and output format in other words). The report
# prints both sets in full. GPUs, context length and repository commit of each local run: data/llm_coding/local_coding_runs.csv.
coder_settings <- data.frame(
  tag         = c("gpt", "qwen25", "phi4", "mistral24b", "qwen38", "mistral24b_reworded"),
  Coder       = c("GPT-4o", "Qwen2.5-7B", "phi-4", "Mistral-Small-24B", "Qwen3.8-27B", "Mistral-Small-24B, reworded"),
  Model       = c("gpt-4o-2024-08-06 (OpenAI API)", "Qwen/Qwen2.5-7B-Instruct", "microsoft/phi-4",
                  "mistralai/Mistral-Small-24B-Instruct-2501", "Qwen/Qwen3.8-27B-FP8", "mistralai/Mistral-Small-24B-Instruct-2501"),
  Revision    = c("dated snapshot 2024-08-06", "a09a35458c702b33eeacc393d103063234e8bc28", "2db69c1c3e91a05d2c64a3185acfbaf36f744e25",
                  "9527884be6e5616bdd54de542f9ae13384489724", "c3a462cc3d38cf351f3b26cbd763469eeb74ef81", "9527884be6e5616bdd54de542f9ae13384489724"),
  Weights     = c("not disclosed", "BF16", "BF16", "FP8, weights only", "FP8, as published", "FP8, weights only"),
  Temperature = 0,
  Seed        = c("not set", rep("42", 5)),
  Prompts     = c(rep("02_llm_coding.R", 5), "02_llm_coding_prompts_reworded.R"))
SMALL <- "qwen25"   # left out of the headline results; the reliability tables also give alpha with it added

find_root <- function(d) { d <- normalizePath(d); while (!file.exists(file.path(d, ".here")) && dirname(d) != d) d <- dirname(d); if (file.exists(file.path(d, ".here"))) d }
root <- find_root(getwd())   # from the working directory, else from the script's own location (Rscript path/to/02e_...)
if (is.null(root)) { f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)); if (length(f)) root <- find_root(dirname(f)) }
if (is.null(root)) stop("Cannot find the repository root (.here); run from inside the repository")
if (isTRUE(getOption("knitr.in.progress"))) knitr::opts_knit$set(root.dir = root) else setwd(root)   # knitting: later chunks run in root
use_svg <- requireNamespace("svglite", quietly = TRUE)   # svglite needs neither PNG nor Cairo support in R
knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE, results = "asis", dev = if (use_svg) "svglite" else "png")
tab <- function(x, ...) knitr::kable(x, row.names = FALSE, ...)

#+ load, include = FALSE

tags <- trimws(strsplit(Sys.getenv("LLM_TAG", ""), ",")[[1]]); tags <- tags[nzchar(tags)]
if (!length(tags)) tags <- sub("^df_strategy_coded_checkpoint_(.+)\\.rds$", "\\1", list.files("data/llm_coding", "^df_strategy_coded_checkpoint_.+\\.rds$"))
if (!length(tags)) stop("No re-coding found: run 02_llm_coding.R with LLM_TAG set first")
known <- setNames(coder_settings$Coder, coder_settings$tag)[-1]   # display names, smallest model first
tags <- c(intersect(names(known), tags), setdiff(tags, names(known)))
coders <- c(gpt = "GPT-4o", setNames(ifelse(tags %in% names(known), known[tags], tags), tags))
# The GPT-4o themes file sits in data/; every other coded file is in data/llm_coding/
path <- function(base, ext, t) file.path(if (base == "df_convosfin" && t == "gpt") "data" else "data/llm_coding", paste0(base, if (t == "gpt") "" else paste0("_", t), ".", ext))

out <- list()   # long results: section, item, coder, statistic, value
add <- function(section, item, coder, ...) { v <- unlist(list(...)); out[[length(out) + 1]] <<- data.frame(section, item, coder, statistic = names(v), value = unname(v)) }
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ""))))
f <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))

strategies <- c("Rapport", "Critical_Thinking", "Alternative_Explanations", "Credible_Sources", "Harm", "Stories_Examples", "Encourage_Empathy",
                "Socratic_Questioning", "Conflicting_Evidence", "Expert_Consensus", "Common_Ground", "Psychological_Needs", "Inconsistencies_Fallacies",
                "Analogies_Metaphors", "Maintaining_Patience", "Offer_Resources")
quality <- c("ArgumentQuality", "Nuance", "Specificity", "Tone", "EvidenceCount")
items <- c(strategies, quality)
item_label <- function(v) { l <- c(Stories_Examples = "Stories & Examples", Inconsistencies_Fallacies = "Inconsistencies & Fallacies",
                                   Analogies_Metaphors = "Analogies & Metaphors", ArgumentQuality = "Argument Quality", EvidenceCount = "Evidence Count")
  ifelse(v %in% names(l), l[v], gsub("_", " ", v)) }

# Agreement measures (reference first)
kappa <- function(a, b) { l <- union(a, b); t <- table(factor(a, l), factor(b, l)) / length(a); pe <- sum(rowSums(t) * colSums(t)); (sum(diag(t)) - pe) / (1 - pe) }
# Krippendorff's alpha; M = units x coders, NA allowed (Krippendorff 2011, "Computing Krippendorff's alpha-reliability")
kalpha <- function(M) {   # interval metric
  M <- as.matrix(M); m <- rowSums(!is.na(M)); M <- M[m >= 2, , drop = FALSE]; m <- m[m >= 2]
  v <- M; v[is.na(v)] <- 0; s1 <- rowSums(v); s2 <- rowSums(v^2); n <- sum(m)
  Do <- sum((2 * m * s2 - 2 * s1^2) / (m - 1)) / n
  De <- (2 * n * sum(s2) - 2 * sum(s1)^2) / (n * (n - 1))
  1 - Do / De
}
kalpha_nominal <- function(M) {   # nominal metric, from the coincidence matrix
  M <- as.matrix(M); lev <- sort(unique(M[!is.na(M)]))
  N <- matrix(sapply(lev, function(l) rowSums(M == l, na.rm = TRUE)), nrow = nrow(M)); m <- rowSums(N)
  N <- N[m >= 2, , drop = FALSE]; m <- m[m >= 2]
  W <- N / (m - 1); o <- crossprod(N, W); diag(o) <- diag(o) - colSums(W); n <- sum(o)
  1 - ((n - sum(diag(o))) / n) / ((n^2 - sum(rowSums(o)^2)) / (n * (n - 1)))
}
# Classification: per-class precision, recall, F1 (F1 = 0 for a class with no true positives), accuracy, kappa, macro/weighted F1
classify <- function(ref, pred) {
  ok <- !is.na(ref) & !is.na(pred); ref <- ref[ok]; pred <- pred[ok]
  per <- do.call(rbind, lapply(sort(union(ref, pred)), function(l) {
    tp <- sum(pred == l & ref == l); np <- sum(pred == l); ns <- sum(ref == l)
    p <- if (np) tp / np else NA; r <- if (ns) tp / ns else NA
    data.frame(class = l, support = ns, predicted = np, precision = p, recall = r, f1 = if (tp == 0) 0 else 2 * p * r / (p + r))
  }))
  list(n = length(ref), accuracy = mean(ref == pred), kappa = kappa(ref, pred), macro_f1 = mean(per$f1),
       weighted_f1 = sum(per$f1 * per$support) / sum(per$support), per = per)
}
rating <- function(ref, x) {
  ok <- !is.na(ref) & !is.na(x); ref <- ref[ok]; x <- x[ok]
  c(n = length(ref), alpha = kalpha(cbind(ref, x)), spearman = suppressWarnings(cor(ref, x, method = "spearman")),
    mae = mean(abs(x - ref)), mean_diff = mean(x - ref), exact_pct = 100 * mean(x == ref), within1_pct = 100 * mean(abs(x - ref) <= 1))
}
hc1 <- function(m) { X <- model.matrix(m); e <- resid(m); n <- nrow(X); k <- ncol(X); b <- solve(crossprod(X)); V <- n / (n - k) * b %*% crossprod(X * e) %*% b
  se <- sqrt(diag(V)); data.frame(term = names(coef(m)), est = unname(coef(m)), se = unname(se), p = 2 * pt(abs(coef(m) / se), df.residual(m), lower.tail = FALSE)) }

# Data
e <- new.env(); load("data/clean_dfs.RData", envir = e); df_both <- as.data.frame(e$df_both); df_all <- as.data.frame(e$df_all); rm(e)
d0 <- df_both[!duplicated(df_both$ResponseId), ]
real_reply <- sapply(1:4, function(r) { x <- trimws(as.character(d0[[paste0("GPTResponse_", r)]])); !is.na(x) & nchar(x) >= 10 })
real_key <- unlist(lapply(1:4, function(r) paste(d0$ResponseId, r)[real_reply[, r]]))
placeholder_ids <- d0$ResponseId[rowSums(real_reply) == 0 & !is.na(d0$GPTResponse_1)]

coverage <- list()
load_turns <- function(t) {
  ps <- path("df_strategy_coded_checkpoint", "rds", t); pn <- path("df_nuance_clearclaim_checkpoint", "rds", t)
  if (!file.exists(ps) || !file.exists(pn)) return(NULL)
  st <- readRDS(ps); nu <- readRDS(pn)
  pe_s <- if ("parse_error" %in% names(st)) st$parse_error %in% TRUE else rep(FALSE, nrow(st))
  pe_n <- if ("parse_error" %in% names(nu)) nu$parse_error %in% TRUE else rep(FALSE, nrow(nu))
  bad_s <- length(unique(st$ResponseId[pe_s])); bad_n <- length(unique(nu$ResponseId[pe_n]))
  st <- st[!pe_s, ]; st <- st[!duplicated(paste(st$ResponseId, st$round)), ]; st$round <- as.numeric(st$round)
  for (v in setdiff(items, "Nuance")) st[[v]] <- suppressWarnings(as.numeric(st[[v]]))
  nu <- nu[!pe_n, ]
  st$Nuance <- suppressWarnings(as.numeric(nu$Nuance))[match(paste(st$ResponseId, st$round), paste(nu$ResponseId, as.numeric(nu$round)))]
  real <- paste(st$ResponseId, st$round) %in% real_key
  kept <- st[real, c("ResponseId", "round", items)]
  oob <- sum(sapply(setdiff(items, "EvidenceCount"), function(v) sum(!is.na(kept[[v]]) & (kept[[v]] < 0 | kept[[v]] > 10))))
  coverage[[t]] <<- c(conversations = length(unique(kept$ResponseId)), unparseable_strategy = bad_s, unparseable_nuance = bad_n,
                      turns_kept = nrow(kept), turns_dropped = sum(!real), ratings_out_of_range = oob)
  kept
}
turns <- Filter(Negate(is.null), lapply(setNames(names(coders), names(coders)), load_turns))
coders <- coders[names(coders) %in% c(names(turns), tags)]
alts <- setdiff(names(coders), "gpt")
coder_colours <- c(`GPT-4o` = "#1A1A1A", `Qwen2.5-7B` = "#A6A6A6", `phi-4` = "#4158A6", `Mistral-Small-24B` = "#D9822B", `Qwen3.8-27B` = "#008B8B", `Mistral-Small-24B, reworded` = "#A64521")
pal <- coder_colours[intersect(names(coder_colours), coders)]   # one colour per coder in every figure
if (any(!coders %in% names(pal))) pal <- c(pal, setNames(scales::hue_pal()(sum(!coders %in% names(pal))), coders[!coders %in% names(pal)]))
convs <- lapply(setNames(names(coders), names(coders)), function(t) { p <- path("df_convosfin", "xlsx", t); if (file.exists(p)) as.data.frame(read_excel(p)) })
nlp <- read_excel("data/threat_all_statement_nlp.xlsx")
filters <- lapply(setNames(alts, alts), function(t) { p <- file.path("data/llm_coding", paste0("conspiracy_filter_", t, ".rds")); if (file.exists(p)) readRDS(p) })
means <- lapply(turns, function(tt) { m <- aggregate(tt[, items], list(ResponseId = tt$ResponseId), function(x) mean(x, na.rm = TRUE)); names(m)[-1] <- paste0(items, "_mean"); m })

# Coder groups: `shown` = every coder except the small model (figures, average, verdicts); `main` = the same without the
# reworded-prompt runs (headline reliability); `variants` = reworded-prompt runs, each compared with the model's original run.
variants <- grep("_reworded$", names(turns), value = TRUE); variants <- variants[sub("_reworded$", "", variants) %in% names(turns)]
variant_base <- setNames(sub("_reworded$", "", variants), variants)
shown <- setdiff(names(turns), SMALL)
main <- setdiff(shown, variants)
with_small <- c(main, intersect(SMALL, names(turns)))
main_label <- paste(coders[main], collapse = ", ")

# Wide data, one column per item and coder ("Tone.gpt"): AI turns and conversation means
wide_turns <- Reduce(function(a, b) merge(a, b, by = c("ResponseId", "round"), all = TRUE),
                     lapply(names(turns), function(t) { x <- turns[[t]]; names(x)[-(1:2)] <- paste0(names(x)[-(1:2)], ".", t); x }))
wide_means <- Reduce(function(a, b) merge(a, b, by = "ResponseId", all = TRUE),
                     lapply(names(means), function(t) { x <- means[[t]]; names(x)[-1] <- paste0(sub("_mean$", "", names(x)[-1]), ".", t); x }))
alpha_items <- function(W, cods) sapply(items, function(v) if (length(cods) < 2) NA_real_ else kalpha(W[, paste0(v, ".", cods), drop = FALSE]))

# Categorical codes, one column per coder: conspiracy filter ("a"/"b"; anything else = no valid code) and claim theme
ref_f <- setNames(substr(nlp$Conspiracy, 1, 1), nlp$ResponseId)
filter_codes <- c(list(gpt = data.frame(ResponseId = names(ref_f), code = unname(ref_f))),
                  lapply(Filter(Negate(is.null), filters), function(a) data.frame(ResponseId = a$ResponseId, code = a$Conspiracy)))
theme_codes <- lapply(Filter(Negate(is.null), convs), function(x) data.frame(ResponseId = x$ResponseId, code = trimws(x$ConspiracyTheme_Main)))
wide_codes <- function(lst, valid = NULL) Reduce(function(a, b) merge(a, b, by = "ResponseId", all = TRUE), lapply(names(lst), function(t) {
  x <- lst[[t]][!duplicated(lst[[t]]$ResponseId), ]; if (!is.null(valid)) x$code[!x$code %in% valid] <- NA; setNames(x, c("ResponseId", t)) }))
wide_filter <- wide_codes(filter_codes, c("a", "b")); wide_theme <- wide_codes(theme_codes)
alpha_codes <- function(W, cods) { cods <- intersect(cods, names(W)); if (length(cods) < 2) NA_real_ else kalpha_nominal(W[, cods, drop = FALSE]) }

# Prompts, read from the scripts that sent them
read_prompts <- function(file) { e <- new.env(); if (file.exists(file)) for (x in parse(file))
  if (is.call(x) && identical(x[[1]], as.name("<-")) && is.name(x[[2]]) && grepl("_prompt$", as.character(x[[2]]))) eval(x, e); mget(ls(e), e) }
prompts <- read_prompts("scripts/02_llm_coding.R"); prompts_reworded <- read_prompts("scripts/02_llm_coding_prompts_reworded.R")

#' ## Coders, settings and prompts
#'
#' Every coder got the same requests: the prompt as the system message, the text to code as the user message,
#' temperature 0 and no other sampling parameter. GPT-4o was called through the OpenAI API without a seed; at
#' temperature 0 its output is close to, but not exactly, deterministic. The open-weight models ran at a fixed
#' Hugging Face revision on vLLM 0.8.3 (Qwen3.8-27B on vLLM 0.35.0, with its thinking mode off; prefix caching off, none of
#' the model's own sampling defaults, server seed 42, at most 4,096 new tokens), so they decode greedily. Hardware, context length and repository commit of each
#' local run are in `data/llm_coding/local_coding_runs.csv`.

cs <- coder_settings[coder_settings$tag %in% names(coders), -1]
tab(cs, col.names = c("Coder", "Model", "Weights revision", "Precision", "Temperature", "Seed", "Prompts"))

#' The prompts, verbatim (click to open). The reworded prompts ask for the same thing in other words: the same items,
#' definitions, scale anchors, category names and output format, in the same order, so differences between the two
#' runs come from the wording alone.

prompt_info <- c(
  conspiracy_prompt = "Conspiracy filter (defines the analytic sample). Input: the participant's claim as restated in the survey (conRestatement).",
  theme_prompt      = "Claim theme. Input: the participant's first message.",
  evidence_prompt   = "EvidenceFreq. Input: all of the AI's replies in the conversation, joined.",
  strategy_prompt   = "16 strategies and 5 quality ratings for each AI turn. Input: the transcript, \"Persuader, Response 1: ...\", \"Respondent, Response 1: ...\", and so on.",
  nuance_prompt     = "Nuance (clear-claim definition) for each AI turn. Input: the same transcript.")
html_pre <- function(s) {   # pandoc keeps <pre> verbatim; escape HTML and keep it on one line so it stays one block
  for (ch in c("&", "<", ">")) s <- gsub(ch, sprintf("&#%d;", utf8ToInt(ch)), s, fixed = TRUE)
  paste0("<pre style=\"white-space: pre-wrap; font-size: 85%;\">", gsub("\n", "&#10;", s, fixed = TRUE), "</pre>")
}
for (p in names(prompt_info)) if (!is.null(prompts[[p]])) {
  cat(sprintf("\n\n<details><summary><b>%s</b> %s</summary>%s%s</details>\n\n", sub("_prompt$", "", p), prompt_info[[p]],
              paste0("<p><i>Original (", paste(coders[setdiff(names(coders), variants)], collapse = ", "), ")</i></p>", html_pre(prompts[[p]])),
              if (length(variants) && !is.null(prompts_reworded[[p]])) paste0("<p><i>Reworded (", paste(coders[variants], collapse = ", "), ")</i></p>", html_pre(prompts_reworded[[p]])) else ""))
}

#' ## Coverage
#'
#' Conversations and AI turns each model coded. "Unparseable" conversations got a reply that was not valid JSON and have no
#' codes; "turns dropped" are rounds without a real AI reply (see the notes above).

cov <- do.call(rbind, lapply(names(coverage), function(t) { add("Coverage", "all", coders[[t]], coverage[[t]]); data.frame(Coder = coders[[t]], t(coverage[[t]])) }))
tab(cov, col.names = c("Coder", "Conversations", "Unparseable (strategy pass)", "Unparseable (nuance pass)", "AI turns kept", "Turns dropped", "Ratings outside 0-10"))

#' ## Score distributions
#'
#' How each coder uses the 0 to 10 scale on every item, over all the AI turns it coded. Scores are whole numbers, so each
#' curve is a smoothed histogram: a Gaussian kernel density bounded to 0 to 10, with the same bandwidth (0.5) for every
#' curve. Each panel has its own vertical scale, so compare the shapes of the curves within a panel, not heights between
#' panels. Evidence Count is a count with no upper limit and is left out. Dashed lines mark each coder's mean score.

#+ fig-score-distributions, fig.width = 12, fig.height = 11
dist_items <- setdiff(items, "EvidenceCount")
dd <- do.call(rbind, lapply(shown, function(t) { tt <- turns[[t]]
  data.frame(coder = coders[[t]], item = rep(dist_items, each = nrow(tt)), score = unlist(tt[, dist_items], use.names = FALSE)) }))
dd <- dd[!is.na(dd$score), ]
dd$coder <- factor(dd$coder, levels = coders[shown])
dd$item <- factor(item_label(dd$item), levels = item_label(dist_items))
dd_means <- aggregate(score ~ coder + item, data = dd, FUN = mean)   # one mean per coder and item
fig_dist <- ggplot(dd, aes(x = score, colour = coder)) +
  geom_line(stat = "density", bounds = c(0, 10), bw = .5, n = 101, linewidth = .6) +
  geom_vline(data = dd_means, aes(xintercept = score, colour = coder), linetype = "dashed", linewidth = .4) +
  scale_colour_manual(values = pal) +
  scale_x_continuous(breaks = c(0, 5, 10), limits = c(0, 10)) +
  facet_wrap(~item, ncol = 4, scales = "free_y") +
  labs(x = "Score given to the AI reply (0 to 10)", y = "Density (own scale in each panel)", colour = NULL) +
  theme_classic() +
  theme(legend.position = "top", legend.margin = margin(0, 0, 0, 0), axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        strip.background = element_blank(), strip.text = element_text(face = "bold")) +
  guides(colour = guide_legend(nrow = 1))
if (isTRUE(getOption("knitr.in.progress"))) print(fig_dist)
dir.create("figures/supplement", recursive = TRUE, showWarnings = FALSE)
if (use_svg) ggsave("figures/supplement/fig-score-distributions.svg", fig_dist, device = svglite::svglite, width = 12, height = 11)
ggsave("figures/supplement/fig-score-distributions.png", fig_dist, width = 12, height = 11, dpi = 300)   # the supplement's copy

#' ## Reliability: do the coders agree?
#'
#' Krippendorff's alpha across the models with the original prompts, computed on the AI turns (the unit that was coded)
#' and on each participant's conversation means (what the models use). The other columns ask where any disagreement comes
#' from: alpha between the open models alone (without GPT-4o), alpha with the small model added, and alpha between one
#' model's runs with the original and the reworded prompts. The verdict uses the turn-level alpha.

verdict <- function(a) ifelse(is.na(a), "", ifelse(a >= .8, "Reliable", ifelse(a >= .667, "Tentative", "Not reliable")))
rel <- data.frame(item = items, main = alpha_items(wide_turns, main), open = alpha_items(wide_turns, setdiff(main, "gpt")),
                  conv = alpha_items(wide_means, main), plus_small = alpha_items(wide_turns, with_small),
                  prompt = if (length(variants)) alpha_items(wide_turns, c(variant_base[[1]], variants[1])) else NA_real_)
rel$verdict <- paste0(verdict(rel$main), ifelse(!is.na(rel$prompt) & rel$prompt < .667, "; changes with the wording", ""))
rel_alpha <- setNames(rel$main, rel$item)
for (i in seq_len(nrow(rel))) add("Reliability", rel$item[i], main_label, c(alpha_turns = rel$main[i], alpha_without_gpt = rel$open[i],
  alpha_conversation_means = rel$conv[i], alpha_with_small = rel$plus_small[i], alpha_original_vs_reworded = rel$prompt[i]))
r <- rel[order(-rel$main), ]
tab(data.frame(Item = item_label(r$item), f(r$main), f(r$open), f(r$conv), f(r$plus_small), f(r$prompt), Verdict = r$verdict, check.names = FALSE),
    col.names = c("Item", paste0("AI turns (", main_label, ")"), paste0("Without GPT-4o (", paste(coders[setdiff(main, "gpt")], collapse = ", "), ")"),
                  "Conversation means", "With Qwen2.5-7B added",
                  if (length(variants)) paste(coders[[variant_base[[1]]]], "original vs reworded prompts") else "Original vs reworded prompts", "Verdict"),
    caption = "Krippendorff's alpha (interval). Reliable: at least .80; tentative: .667 to .80; not reliable: below .667")

#' The two categorical codes, with nominal alpha: the conspiracy filter (which participants are analysed) and the
#' claim theme.

cr <- data.frame(Code = c("Conspiracy filter", "Claim theme"),
                 main = c(alpha_codes(wide_filter, main), alpha_codes(wide_theme, main)),
                 open = c(alpha_codes(wide_filter, setdiff(main, "gpt")), alpha_codes(wide_theme, setdiff(main, "gpt"))),
                 plus_small = c(alpha_codes(wide_filter, with_small), alpha_codes(wide_theme, with_small)),
                 prompt = if (length(variants)) c(alpha_codes(wide_filter, c(variant_base[[1]], variants[1])), alpha_codes(wide_theme, c(variant_base[[1]], variants[1]))) else NA_real_)
for (i in 1:2) add("Reliability", cr$Code[i], main_label, c(alpha = cr$main[i], alpha_without_gpt = cr$open[i], alpha_with_small = cr$plus_small[i], alpha_original_vs_reworded = cr$prompt[i]))
tab(data.frame(cr$Code, f(cr$main), f(cr$open), f(cr$plus_small), f(cr$prompt), verdict(cr$main)),
    col.names = c("Code", main_label, "Without GPT-4o", "With Qwen2.5-7B added", "Original vs reworded prompts", "Verdict"),
    caption = "Krippendorff's alpha (nominal)")

#' ### Prompt wording
#'
#' The same model with the original and the reworded prompts. Agreement here is the share of each code that does not
#' depend on the exact wording. The mean difference shows whether the reworded prompts shift scores up (+) or down (-).

if (length(variants)) for (v in variants) {
  b <- variant_base[[v]]; j <- merge(turns[[b]], turns[[v]], by = c("ResponseId", "round"), suffixes = c("_o", "_r"))
  jm <- merge(means[[b]], means[[v]], by = "ResponseId", suffixes = c("_o", "_r"))
  ps <- do.call(rbind, lapply(items, function(i) { s <- rating(j[[paste0(i, "_o")]], j[[paste0(i, "_r")]])
    s <- c(s, alpha_conversation_means = kalpha(cbind(jm[[paste0(i, "_mean_o")]], jm[[paste0(i, "_mean_r")]]))); add("Prompt wording", i, coders[[v]], s)
    data.frame(Item = item_label(i), n = f(s[["n"]], 0), alpha = f(s[["alpha"]]), rho = f(s[["spearman"]]), conv = f(s[["alpha_conversation_means"]]),
               diff = paste0(ifelse(s[["mean_diff"]] >= 0, "+", ""), f(s[["mean_diff"]])), exact = paste0(f(s[["exact_pct"]], 0), "% / ", f(s[["within1_pct"]], 0), "%")) }))
  print(tab(ps, col.names = c("Item", "AI turns", "Alpha", "Spearman", "Alpha, conversation means", "Mean difference (reworded - original)", "Exact / within one point"),
            caption = paste0(coders[[b]], ": original vs reworded prompts")))
  fo <- filter_codes[[b]]; fr <- filter_codes[[v]]; ids <- intersect(fo$ResponseId, fr$ResponseId)
  x <- fo$code[match(ids, fo$ResponseId)]; y <- fr$code[match(ids, fr$ResponseId)]; ok <- x %in% c("a", "b") & y %in% c("a", "b")
  th_o <- theme_codes[[b]]; th_r <- theme_codes[[v]]; tid <- intersect(th_o$ResponseId, th_r$ResponseId)
  pk <- c(filter_kappa = kappa(x[ok], y[ok]), filter_agree_pct = 100 * mean(x[ok] == y[ok]), filter_share_a_original = mean(x[ok] == "a"), filter_share_a_reworded = mean(y[ok] == "a"),
          theme_kappa = if (length(tid)) kappa(th_o$code[match(tid, th_o$ResponseId)], th_r$code[match(tid, th_r$ResponseId)]) else NA)
  add("Prompt wording", "categorical codes", coders[[v]], pk)
  print(tab(data.frame(Code = c("Conspiracy filter", "Claim theme"), `Cohen's kappa` = f(pk[c("filter_kappa", "theme_kappa")], 3),
                 Note = c(sprintf("%s%% agree; share coded conspiracy %s (original) vs %s (reworded)", f(pk[["filter_agree_pct"]], 1), f(pk[["filter_share_a_original"]], 3), f(pk[["filter_share_a_reworded"]], 3)), ""), check.names = FALSE)))
} else cat("No reworded-prompt run found (data/llm_coding/*_<tag>_reworded.*).\n")

#' ## Do the conclusions change?
#'
#' ### Main effects in each coder's sample
#'
#' The codes enter the main results only through the conspiracy filter, which defines the analytic sample (participants
#' whose claim the filter coded as an election conspiracy). Treatment effects (baseline-adjusted, HC1) in the sample each
#' coder's filter defines; Study 1 against Adversarial Dialogue, Study 2 against cats-and-dogs (level `Control` in the
#' data). Cells: b (p), n. The samples differ in size, so a smaller sample can lose significance with the same effect.
#' The verdict leaves out Qwen2.5-7B.

da <- df_all; base <- da[da$ScreenedDummy %in% 0 & da$Drop %in% "Keep", ]
fit_study <- function(d, study, ref) do.call(rbind, lapply(list(c("2020 Denialism", "ER0Norm_Post", "ER0Norm_Pre"), c("Claim Certainty", "Sureness_Post_1", "Sureness_Pre_1")), function(o) {
  d <- d[d$Study == study, ]; d$ConditionRaw <- relevel(factor(as.character(d$ConditionRaw)), ref); d$ConditionChat <- relevel(factor(as.character(d$ConditionChat)), "Chat")
  d$pre_c <- as.numeric(d[[o[3]]]) - mean(as.numeric(d[[o[3]]]), na.rm = TRUE)
  m <- hc1(lm(reformulate(c("pre_c", "ConditionRaw", if (study == 1) "ConditionChat"), o[2]), data = d)); m <- m[grepl("^ConditionRaw", m$term), ]
  data.frame(effect = paste0("Study ", study, ", ", o[1], ", ", sub("ConditionRaw", "", m$term), " vs ", ref), b = m$est, p = m$p, n = nrow(d))
}))
samples <- c(list(gpt = base[base$Conspiracy %in% "Conspiracy", ]),
             lapply(Filter(Negate(is.null), filters), function(a) base[base$ResponseId %in% a$ResponseId[a$Conspiracy %in% "a"], ]))
me <- do.call(rbind, lapply(names(samples), function(t) { r <- rbind(fit_study(samples[[t]], 1, "Adversarial Dialogue"), fit_study(samples[[t]], 2, "Control"))
  for (i in seq_len(nrow(r))) add("Main effects by filter", r$effect[i], coders[[t]], c(b = r$b[i], p = r$p[i], n = r$n[i])); r$t <- t; r }))
mw <- data.frame(Effect = unique(me$effect))
for (t in names(samples)) { x <- me[me$t == t, ]; k <- match(mw$Effect, x$effect); mw[[paste(coders[[t]], "filter")]] <- sprintf("%s%s (p = %s), n = %d", f(x$b[k]), stars(x$p[k]), f(x$p[k], 3), x$n[k]) }
mw$Verdict <- sapply(mw$Effect, function(e) { x <- me[me$effect == e & me$t != SMALL, ]; s <- sign(x$b); sg <- x$p < .05
  if (length(unique(s)) > 1) "Direction depends on the coder" else if (all(sg)) "Holds with every coder" else if (any(sg)) "Same direction; significance varies" else "Not significant with any coder" })
tab(mw)

#' ### Strategy models
#'
#' The paper's net-of-other-items models (`08_results_strategies.Rmd`): post-chat outcome on baseline, condition, study and
#' every participant's 21 conversation means, HC1 standard errors, refit with each coder's scores. The figure shows, for
#' both outcomes, every item that is significant (p < .05) with at least one coder, as `fig-strategy-quality-significant`
#' does for GPT-4o alone; each item's alpha across the models with the original prompts is in brackets. Filled points:
#' p < .05. Qwen2.5-7B is not shown. The thicker line averages the coders shown: each participant's scores are averaged over those coders and the same
#' model is refit, so it is the estimate for the averaged scores and not the midpoint of the coders' estimates.

df_both$ConditionRaw <- relevel(factor(df_both$ConditionRaw), "Control")
outcomes <- list(c("2020 Denialism", "ER0Norm_Post", "ER0Norm_Pre_center"), c("Claim Certainty", "Sureness_Post_1", "Sureness_Pre_center"))
strategy_model <- function(scores, t, section, label) bind_rows(lapply(outcomes, function(o) {
  m <- hc1(lm(reformulate(c(o[3], "ConditionRaw", "Study", paste0(items, "_mean")), o[2]), data = merge(df_both, scores, by = "ResponseId", all.x = TRUE)))
  m <- m[m$term %in% paste0(items, "_mean"), ]
  for (i in seq_len(nrow(m))) add(section, paste(o[1], sub("_mean$", "", m$term[i])), label, c(b = m$est[i], se = m$se[i], p = m$p[i]))
  data.frame(t = t, outcome = o[1], item = sub("_mean$", "", m$term), b = m$est, se = m$se, p = m$p) }))
sm <- bind_rows(lapply(names(means), function(t) strategy_model(means[[t]], t, "Strategy models", coders[[t]])))
AVG <- "All coders, averaged scores"   # scores of the coders in `shown` averaged per participant, then the same model
means_avg <- bind_rows(means[shown]) %>% group_by(ResponseId) %>% summarise(across(everything(), ~ mean(.x, na.rm = TRUE)))
sm_avg <- strategy_model(means_avg, "average", "Strategy models: average of all coders", AVG)
sig_any <- unique(sm[sm$p < .05 & sm$t %in% shown, c("outcome", "item")])   # significant with at least one coder

#+ fig-strategy-coders, fig.width = 9, fig.height = 10
plot_items <- unique(c(sig_any$item, sm_avg$item[sm_avg$p < .05]))
g20 <- sm[sm$t == "gpt" & sm$outcome == "2020 Denialism", ]
ord <- g20$item[order(g20$b)]; ord <- ord[ord %in% plot_items]   # as in 08: strongest reduction of 2020 Denialism at the bottom
fmt_a <- function(a) sub("^(-?)0\\.", "\\1.", f(a))
ylab <- setNames(sprintf("%s [%s]", item_label(ord), fmt_a(rel_alpha[ord])), ord)
pd <- bind_rows(sm, sm_avg) %>% filter(t != SMALL, item %in% plot_items)
pd$label <- factor(ylab[pd$item], levels = ylab)
pd$coder <- factor(c(coders, average = AVG)[pd$t], levels = c(coders[shown], AVG))
pd$sig <- factor(ifelse(pd$p < .05, "p < .05", "p ≥ .05"), levels = c("p < .05", "p ≥ .05"))
dodge <- position_dodge(width = .8, orientation = "y", reverse = TRUE)   # GPT-4o on top within each item, the average at the bottom
fig <- ggplot(pd, aes(x = b, y = label, colour = coder, shape = sig, group = coder)) +
  geom_hline(yintercept = seq_along(levels(pd$label))[-1] - .5, colour = "grey92") +
  geom_vline(xintercept = 0, colour = "darkgray", alpha = .4, linewidth = .8, linetype = "dashed") +
  geom_linerange(aes(xmin = b - 1.96 * se, xmax = b + 1.96 * se, linewidth = coder == AVG), position = dodge) +
  geom_point(aes(size = coder == AVG), position = dodge, fill = "white", stroke = .9) +
  scale_colour_manual(values = c(pal, setNames("#A855D9", AVG))) +
  scale_linewidth_manual(values = c(`FALSE` = .7, `TRUE` = 1.2), guide = "none") +
  scale_size_manual(values = c(`FALSE` = 2.2, `TRUE` = 2.7), guide = "none") +
  scale_shape_manual(values = c(`p < .05` = 16, `p ≥ .05` = 21), drop = FALSE) +
  facet_wrap(~outcome, scales = "free_x") +
  labs(x = "Effect of a 1-point higher conversation mean on the post-intervention outcome (b, 95% CI)", y = NULL, colour = NULL, shape = NULL,
       caption = paste0("Brackets: Krippendorff's alpha across ", main_label, " (AI turns).")) +
  theme_classic() +
  theme(legend.position = "top", legend.location = "plot", legend.box = "vertical", legend.margin = margin(0, 0, 0, 0), plot.caption = element_text(hjust = 0, colour = "grey30")) +
  guides(colour = guide_legend(nrow = 2, order = 1), shape = guide_legend(order = 2))
if (isTRUE(getOption("knitr.in.progress"))) print(fig)
dir.create("figures/supplement", recursive = TRUE, showWarnings = FALSE)
if (use_svg) ggsave("figures/supplement/fig-strategy-quality-coders.svg", fig, device = svglite::svglite, width = 9, height = 10)
ggsave("figures/supplement/fig-strategy-quality-coders.png", fig, width = 9, height = 10, dpi = 300)   # the manuscript's copy

#' Which findings hold? For each coefficient significant with at least one coder, whether it keeps its sign and its
#' significance across `r paste(coders[shown], collapse = ", ")`.

rb <- do.call(rbind, lapply(seq_len(nrow(sig_any)), function(i) {
  x <- sm[sm$outcome == sig_any$outcome[i] & sm$item == sig_any$item[i], ]; x <- x[match(shown, x$t), ]
  g <- x[x$t == "gpt", ]; s <- sign(x$b); sg <- x$p < .05
  v <- if (all(sg) && length(unique(s)) == 1) "Holds with every coder" else if (length(unique(s)) == 1) "Same direction; significance varies" else "Direction depends on the coder"
  add("Strategy models: robustness", paste(sig_any$outcome[i], sig_any$item[i]), paste(coders[shown], collapse = ", "),
      c(same_sign_as_gpt = sum(s == sign(g$b)), significant = sum(sg), coders = nrow(x)))
  data.frame(rank = match(v, c("Holds with every coder", "Same direction; significance varies", "Direction depends on the coder")), Outcome = sig_any$outcome[i],
             Item = item_label(sig_any$item[i]), Alpha = f(rel_alpha[[sig_any$item[i]]]), GPT = paste0(f(g$b), stars(g$p)),
             Same = sprintf("%d of %d", sum(s == sign(g$b)), nrow(x)), Sig = if (any(sg)) paste(coders[x$t[sg]], ifelse(s[sg] > 0, "(+)", "(-)"), collapse = ", ") else "none", Verdict = v)
}))
rb <- rb[order(rb$rank, rb$Outcome, rb$Item), -1]
tab(rb, col.names = c("Outcome", "Item", "Alpha", "GPT-4o (paper)", "Same sign as GPT-4o", "Significant with", "Verdict"))

#' The same coefficients for every model, Qwen2.5-7B included, and how often each model matches GPT-4o over all 42.

cw <- sig_any; for (t in names(means)) { x <- sm[sm$t == t, ]; k <- match(paste(cw$outcome, cw$item), paste(x$outcome, x$item)); cw[[coders[[t]]]] <- paste0(f(x$b[k]), stars(x$p[k])) }
k <- match(paste(cw$outcome, cw$item), paste(sm_avg$outcome, sm_avg$item)); cw[[AVG]] <- paste0(f(sm_avg$b[k]), stars(sm_avg$p[k]))
cw$item <- item_label(cw$item)
print(tab(cw[order(cw$outcome, cw$item), ], col.names = c("Outcome", "Item", coders[names(means)], AVG), caption = "Coefficient per 1-point higher conversation mean (* p < .05, ** p < .01, *** p < .001)"))
g <- sm[sm$t == "gpt", ]
cnt <- do.call(rbind, lapply(setdiff(names(means), "gpt"), function(t) { x <- sm[sm$t == t, ]; k <- match(paste(g$outcome, g$item), paste(x$outcome, x$item))
  s <- c(same_sign = sum(sign(x$b[k]) == sign(g$b)), sig_gpt = sum(g$p < .05), sig_model = sum(x$p < .05), sig_both_same_sign = sum(g$p < .05 & x$p[k] < .05 & sign(x$b[k]) == sign(g$b)))
  add("Strategy models: summary", "42 coefficients", coders[[t]], s); data.frame(Coder = coders[[t]], t(s)) }))
tab(cnt, col.names = c("Coder", "Same sign as GPT-4o (of 42)", "Significant, GPT-4o", "Significant, model", "Significant in both, same sign"))

#' ## Agreement with GPT-4o (not accuracy)
#'
#' Each model against GPT-4o, the coder the paper used. These figures show where and how a model differs from GPT-4o
#' (for example, which one is stricter), not which is right: precision, recall and F1 here are agreement with GPT-4o, and
#' would be accuracy only against human codes.
#'
#' ### Conspiracy filter
#'
#' Whether the participant's restated claim is an election conspiracy ("a") or not ("b"). Recall on "a" is the share of
#' GPT-4o's sample a model keeps, and precision the share of a model's sample that GPT-4o also has. Replies other than
#' "a" or "b" count as not valid and are left out.

fil <- do.call(rbind, lapply(names(Filter(Negate(is.null), filters)), function(t) {
  a <- filters[[t]]; ids <- intersect(names(ref_f)[ref_f %in% c("a", "b")], a$ResponseId); pred <- a$Conspiracy[match(ids, a$ResponseId)]
  valid <- pred %in% c("a", "b"); r <- ref_f[ids][valid]; p <- pred[valid]; cm <- classify(r, p); pa <- cm$per[cm$per$class == "a", ]; pb <- cm$per[cm$per$class == "b", ]
  s <- c(n = cm$n, not_valid = sum(!valid), share_a_gpt = mean(r == "a"), share_a_model = mean(p == "a"), accuracy = cm$accuracy, kappa = cm$kappa,
         precision_a = pa$precision, recall_a = pa$recall, f1_a = pa$f1, precision_b = pb$precision, recall_b = pb$recall, f1_b = pb$f1, macro_f1 = cm$macro_f1,
         a_to_b = sum(r == "a" & p == "b"), b_to_a = sum(r == "b" & p == "a"))
  add("Conspiracy filter (agreement with GPT-4o)", "a = election conspiracy", coders[[t]], s); data.frame(t = t, stat = names(s), value = s)
}))
if (!is.null(fil)) {
  w <- pivot_wider(fil, names_from = t, values_from = value)
  lab <- c(n = "Claims compared", not_valid = "Model reply not a or b", share_a_gpt = "Share 'a', GPT-4o", share_a_model = "Share 'a', model", accuracy = "Agreement",
           kappa = "Cohen's kappa", precision_a = "Precision, a", recall_a = "Recall, a", f1_a = "F1, a", precision_b = "Precision, b", recall_b = "Recall, b",
           f1_b = "F1, b", macro_f1 = "Macro F1", a_to_b = "GPT-4o a, model b", b_to_a = "GPT-4o b, model a")
  w <- data.frame(Measure = lab[w$stat], lapply(w[, -1], function(x) ifelse(w$stat %in% c("n", "not_valid", "a_to_b", "b_to_a"), f(x, 0), f(x, 3))), check.names = FALSE)
  names(w)[-1] <- coders[names(w)[-1]]; tab(w, caption = "Agreement with GPT-4o (GPT-4o as the reference; not accuracy)")
}

#' ### Claim themes
#'
#' The high-level category of the participant's first message (8 labels). Per-theme precision, recall and F1 with GPT-4o
#' as the reference, then the overall measures. Support = conversations GPT-4o put in that theme.

th <- lapply(setNames(alts, alts), function(t) {
  if (is.null(convs[[t]]) || is.null(convs$gpt)) return(NULL)
  j <- merge(convs$gpt[, c("ResponseId", "ConspiracyTheme_Main")], convs[[t]][, c("ResponseId", "ConspiracyTheme_Main")], by = "ResponseId", suffixes = c("_g", "_a"))
  cm <- classify(j$ConspiracyTheme_Main_g, j$ConspiracyTheme_Main_a)
  add("Claim theme (agreement with GPT-4o)", "all themes", coders[[t]], c(n = cm$n, accuracy = cm$accuracy, kappa = cm$kappa, macro_f1 = cm$macro_f1, weighted_f1 = cm$weighted_f1))
  for (i in seq_len(nrow(cm$per))) add("Claim theme (agreement with GPT-4o)", cm$per$class[i], coders[[t]], unlist(cm$per[i, -1]))
  cm
})
th <- Filter(Negate(is.null), th)
if (length(th)) {
  cls <- sort(unique(unlist(lapply(th, function(x) x$per$class))))
  per <- data.frame(Theme = cls, Support = sapply(cls, function(l) { s <- th[[1]]$per$support[th[[1]]$per$class == l]; if (length(s)) s else 0 }), check.names = FALSE)
  for (t in names(th)) per[[coders[[t]]]] <- sapply(cls, function(l) { r <- th[[t]]$per[th[[t]]$per$class == l, ]
    if (!nrow(r)) "" else sprintf("%s / %s / %s", f(r$precision), f(r$recall), f(r$f1)) })
  print(tab(per[order(-per$Support), ], caption = "Precision / recall / F1 by theme, agreement with GPT-4o"))
  tab(data.frame(Measure = c("Conversations", "Agreement", "Cohen's kappa", "Macro F1", "Weighted F1"),
                 sapply(th, function(x) c(f(x$n, 0), f(x$accuracy, 3), f(x$kappa, 3), f(x$macro_f1, 3), f(x$weighted_f1, 3))), check.names = FALSE) |>
        setNames(c("Measure", coders[names(th)])))
}

#' ### Turn-level ratings
#'
#' Each AI turn's 0-10 ratings (EvidenceCount is a count). Krippendorff's alpha (interval) takes both agreement in
#' ranking and in level into account; Spearman's rho only ranking. MAE is the mean absolute difference from GPT-4o and the
#' mean difference shows whether a model scores higher (+) or lower (-) than GPT-4o on average.

tl <- do.call(rbind, lapply(alts, function(t) {
  if (is.null(turns[[t]])) return(NULL)
  j <- merge(turns$gpt, turns[[t]], by = c("ResponseId", "round"), suffixes = c("_g", "_a"))
  do.call(rbind, lapply(items, function(v) { s <- rating(j[[paste0(v, "_g")]], j[[paste0(v, "_a")]]); add("Turn-level ratings (agreement with GPT-4o)", v, coders[[t]], s)
    data.frame(t = t, item = v, t(s)) }))
}))
wide <- function(d, fmt) { w <- data.frame(Item = item_label(items)); for (t in unique(d$t)) w[[coders[[t]]]] <- sapply(items, function(v) fmt(d[d$t == t & d$item == v, ])); w }
print(tab(wide(tl, function(r) sprintf("%s (%s)", f(r$alpha), f(r$spearman))), caption = "Krippendorff's alpha (Spearman's rho) with GPT-4o"))
print(tab(wide(tl, function(r) sprintf("%s (%s%s)", f(r$mae), ifelse(r$mean_diff >= 0, "+", ""), f(r$mean_diff))), caption = "MAE (mean difference, model minus GPT-4o)"))
tab(wide(tl, function(r) sprintf("%s%% / %s%%", f(r$exact_pct, 0), f(r$within1_pct, 0))), caption = "Exact agreement / within one point")

#' ### Strategy use: detection
#'
#' The 16 strategies are scored 0 ("not used at all") to 10. Here each turn is reduced to used (score above 0) or not.
#' Precision = share of a model's "used" that GPT-4o also scored as used; recall = share of GPT-4o's "used" the model also
#' found.

det <- do.call(rbind, lapply(alts, function(t) {
  if (is.null(turns[[t]])) return(NULL)
  j <- merge(turns$gpt, turns[[t]], by = c("ResponseId", "round"), suffixes = c("_g", "_a"))
  do.call(rbind, lapply(strategies, function(v) {
    g <- j[[paste0(v, "_g")]] > 0; a <- j[[paste0(v, "_a")]] > 0; cm <- classify(g, a); r <- cm$per[cm$per$class == TRUE, ]
    s <- c(n = cm$n, used_gpt_pct = 100 * mean(g, na.rm = TRUE), used_model_pct = 100 * mean(a, na.rm = TRUE), precision = r$precision, recall = r$recall, f1 = r$f1, kappa = cm$kappa)
    add("Strategy use, score > 0 (agreement with GPT-4o)", v, coders[[t]], s); data.frame(t = t, item = v, t(s)) }))
}))
for (t in unique(det$t)) { d <- det[det$t == t, ]
  print(tab(data.frame(Strategy = item_label(d$item), `Used, GPT-4o` = paste0(f(d$used_gpt_pct, 0), "%"), `Used, model` = paste0(f(d$used_model_pct, 0), "%"),
                       Precision = f(d$precision), Recall = f(d$recall), F1 = f(d$f1), check.names = FALSE), caption = paste(coders[[t]], "(agreement with GPT-4o)"))) }

#' ### Evidence counts per conversation
#'
#' EvidenceFreq: pieces of evidence the AI used over the whole conversation (pass 1 of `02_llm_coding.R`). Both sides are capped at 15, as `03b_method_checks.Rmd` does for the paper:
#' GPT-4o's counts include values such as 999, and models sometimes return run-together digits. The last column counts
#' the conversations above the cap (GPT-4o / model).

EV_CAP <- 15
ev <- do.call(rbind, lapply(alts, function(t) {
  if (is.null(convs[[t]]) || is.null(convs$gpt)) return(NULL)
  j <- merge(convs$gpt[, c("ResponseId", "EvidenceFreq")], convs[[t]][, c("ResponseId", "EvidenceFreq")], by = "ResponseId", suffixes = c("_g", "_a"))
  j <- j[!j$ResponseId %in% placeholder_ids, ]
  g <- suppressWarnings(as.numeric(j$EvidenceFreq_g)); a <- suppressWarnings(as.numeric(j$EvidenceFreq_a))
  s <- c(rating(pmin(g, EV_CAP), pmin(a, EV_CAP)), above_cap_gpt = sum(g > EV_CAP, na.rm = TRUE), above_cap_model = sum(a > EV_CAP, na.rm = TRUE))
  add("EvidenceFreq, capped at 15 (agreement with GPT-4o)", "EvidenceFreq", coders[[t]], s)
  data.frame(Coder = coders[[t]], n = f(s[["n"]], 0), alpha = f(s[["alpha"]]), Spearman = f(s[["spearman"]]), MAE = f(s[["mae"]]), `Mean difference` = f(s[["mean_diff"]]),
             Exact = paste0(f(s[["exact_pct"]], 0), "%"), `Above 15` = paste(s[["above_cap_gpt"]], "/", s[["above_cap_model"]]), check.names = FALSE)
}))
if (!is.null(ev)) tab(ev)

#' ### Conversation means
#'
#' The models in the paper use each participant's mean over the conversation. Krippendorff's alpha (Spearman's rho)
#' with GPT-4o.

cl <- do.call(rbind, lapply(alts, function(t) {
  if (is.null(means[[t]])) return(NULL)
  j <- merge(means$gpt, means[[t]], by = "ResponseId", suffixes = c("_g", "_a"))
  do.call(rbind, lapply(items, function(v) { x <- j[[paste0(v, "_mean_g")]]; y <- j[[paste0(v, "_mean_a")]]; ok <- !is.na(x) & !is.na(y)
    s <- c(n = sum(ok), alpha = kalpha(cbind(x, y)), spearman = cor(x[ok], y[ok], method = "spearman")); add("Conversation means (agreement with GPT-4o)", v, coders[[t]], s)
    data.frame(t = t, item = v, t(s)) }))
}))
tab(wide(cl, function(r) sprintf("%s (%s)", f(r$alpha), f(r$spearman))), caption = "Conversation means: Krippendorff's alpha (Spearman's rho) with GPT-4o")

#' ### Every coder: leaving one out, and pairs
#'
#' Krippendorff's alpha over every coder (including the small model and the reworded prompts), and with each coder left
#' out in turn: the coder whose removal raises alpha the most is the one the others disagree with. Then Spearman's rho
#' for every pair of coders.

loo <- cbind(`All coders` = alpha_items(wide_turns, names(turns)),
             sapply(setNames(names(turns), paste("Without", coders[names(turns)])), function(t) alpha_items(wide_turns, setdiff(names(turns), t))))
for (i in seq_along(items)) add("All coders: Krippendorff's alpha", items[i], "all", loo[i, ])
print(tab(data.frame(Item = item_label(items), apply(loo, 2, f), check.names = FALSE), caption = "Krippendorff's alpha, all coders and leaving one out"))
pairs <- combn(names(turns), 2, simplify = FALSE)
pw <- do.call(rbind, lapply(pairs, function(p) {
  j <- merge(turns[[p[1]]], turns[[p[2]]], by = c("ResponseId", "round"), suffixes = c("_a", "_b"))
  rho <- sapply(items, function(v) suppressWarnings(cor(j[[paste0(v, "_a")]], j[[paste0(v, "_b")]], method = "spearman", use = "complete.obs")))
  for (v in items) add("Pairwise Spearman", v, paste(coders[[p[1]]], "vs", coders[[p[2]]]), c(spearman = rho[[v]], n = nrow(j)))
  data.frame(Pair = paste(coders[[p[1]]], "vs", coders[[p[2]]]), `Median of 16 strategies` = f(median(rho[strategies], na.rm = TRUE)), t(f(rho[quality])), check.names = FALSE)
}))
tab(pw, caption = "Spearman's rho between every pair of coders (turn level)")

#+ write, include = FALSE
res <- bind_rows(out); dir.create("results", showWarnings = FALSE); write.csv(res, "results/local_vs_gpt_coding.csv", row.names = FALSE)
message("Wrote results/local_vs_gpt_coding.csv (", nrow(res), " rows; coders: ", paste(coders, collapse = ", "), ")")
