# replication_independent.R
# Independent re-implementation of the sample construction and the main analyses, written from the DOCUMENTED rules
# (Method, the preregistration-deviations table, data/README.md) rather than copied from 01_cleaning.Rmd or the 0x_ scripts.
# Computation uses base R + dplyr only (readxl reads the NLP xlsx); HC1 errors, Tukey p-values, Morris d and Lee bounds
# are written by hand. The result is compared three ways: replication vs the saved output of the author's scripts
# (results/*.rds, data/clean_dfs.RData) vs the numbers typed in the manuscript.
#
# Run from the repository root:  Rscript scripts/replication_independent.R
# Writes results/replication_comparison.csv. Inputs: data/raw/original_dfs_shareable.RData, data/threat_all_statement_nlp.xlsx,
# data/llm_coding/df_strategy_coded_checkpoint.rds, data/llm_coding/df_nuance_clearclaim_checkpoint.rds.
#
# Rule tags:  A = Method / preregistered criterion;  B = the author's additional decision (deviations table / README / code comments).

suppressPackageStartupMessages({library(dplyr); library(readxl)})
set.seed(42)
root <- local({d <- normalizePath(getwd()); while (!file.exists(file.path(d, ".here")) && dirname(d) != d) d <- dirname(d); d})
setwd(root)

# ---------------------------------------------------------------- helpers
hc1_tab <- function(m) {                      # HC1 coefficient table for an lm, aliased terms dropped
  b <- coef(m); ok <- !is.na(b)
  X <- model.matrix(m)[, ok, drop = FALSE]; e <- resid(m); n <- nrow(X); k <- ncol(X)
  bread <- solve(crossprod(X)); V <- n / (n - k) * bread %*% crossprod(X * e) %*% bread
  se <- sqrt(diag(V)); t <- b[ok] / se
  data.frame(term = names(b)[ok], est = unname(b[ok]), se = unname(se), p = 2 * pt(abs(t), df.residual(m), lower.tail = FALSE),
             row.names = NULL)
}
vc_hc1 <- function(m) { X <- model.matrix(m); e <- resid(m); n <- nrow(X); k <- ncol(X); bread <- solve(crossprod(X)); n / (n - k) * bread %*% crossprod(X * e) %*% bread }
cmicalc <- function(df) ifelse(df <= 1, 1, exp(lgamma(df / 2) - log(sqrt(df / 2)) - lgamma((df - 1) / 2)))
morris_d <- function(d, grp, trt, ctl, pre, post) {     # Morris (2008) d_ppc2 on complete pre-post pairs
  d <- d[!is.na(d[[pre]]) & !is.na(d[[post]]) & d[[grp]] %in% c(trt, ctl), ]
  t <- d[d[[grp]] == trt, ]; c <- d[d[[grp]] == ctl, ]
  sdp <- sqrt(((nrow(t) - 1) * var(t[[pre]]) + (nrow(c) - 1) * var(c[[pre]])) / (nrow(t) + nrow(c) - 2))
  cmicalc(nrow(t) + nrow(c) - 2) * ((mean(t[[post]]) - mean(t[[pre]])) - (mean(c[[post]]) - mean(c[[pre]]))) / sdp
}
tukey_p <- function(m, a, b, k = 3) {                   # Tukey-adjusted p for the difference of two coefficients (HC1 covariance)
  co <- coef(m); V <- vc_hc1(m); nm <- names(co)
  est <- (if (is.na(a)) 0 else co[a]) - (if (is.na(b)) 0 else co[b])
  va <- if (is.na(a)) 0 else V[a, a]; vb <- if (is.na(b)) 0 else V[b, b]; cab <- if (is.na(a) || is.na(b)) 0 else V[a, b]
  t <- est / sqrt(va + vb - 2 * cab)
  ptukey(abs(t) * sqrt(2), nmeans = k, df = df.residual(m), lower.tail = FALSE)
}
lee_trim <- function(y_t, y_c, n_t, n_c) {              # Lee (2009) sharp bounds; y_* = observed outcomes, n_* = randomized
  s_t <- length(y_t) / n_t; s_c <- length(y_c) / n_c
  trim_mean <- function(y, p, from) {                   # whole-observation trimming as in attrition::estimator_trim: after sorting, keep an
    y <- sort(y); cdf <- cumsum(rep(1 / length(y), length(y)))   # observation if its cumulative share is above p (drop bottom) or below 1 - p (drop top)
    mean(y[if (from == "top") cdf < 1 - p else cdf > p])
  }
  if (s_t > s_c) { p <- (s_t - s_c) / s_t; c(lower = trim_mean(y_t, p, "top") - mean(y_c), upper = trim_mean(y_t, p, "bottom") - mean(y_c)) }
  else if (s_c > s_t) { p <- (s_c - s_t) / s_c; c(lower = mean(y_t) - trim_mean(y_c, p, "bottom"), upper = mean(y_t) - trim_mean(y_c, p, "top")) }
  else c(lower = mean(y_t) - mean(y_c), upper = mean(y_t) - mean(y_c))
}
cmp <- list()
add <- function(section, item, rep, saved = NA_real_, typed = NA_real_, tol_saved = 1e-6, tol_typed = 0.005, note = "") {
  ok <- function(x, tol) is.na(x) || (is.finite(rep) && abs(rep - x) <= tol)
  st <- if (!ok(saved, tol_saved)) "DIFF vs saved" else if (!ok(typed, tol_typed)) "DIFF vs manuscript" else "OK"
  cmp[[length(cmp) + 1]] <<- data.frame(section, item, replication = rep, saved, manuscript = typed, status = st, note)
}

# ---------------------------------------------------------------- 1. raw data and scoring
load("data/raw/original_dfs_shareable.RData")      # df (Study 1), df_s2 (Study 2), df_text, df_text_s2
keep <- function(d, s) {
  d <- d[, c("ResponseId", "StartDate", "DistributionChannel", "Captcha", "screenquality", "DemRep_C", "nicks", "political_party",
             "messageType", "ChatbotPromptTemplate", "Progress", "Duration (in seconds)", "Sureness_Pre_1", "Sureness_Post_1",
             grep("^ElecRigged", names(d), value = TRUE), grep("^AffPol_(Pre|Post)_[12]$", names(d), value = TRUE))]
  d$Study <- s; d$StartDate <- as.POSIXct(d$StartDate); d[] <- lapply(d, function(x) if (inherits(x, "POSIXct")) x else if (is.factor(x)) as.character(x) else x)
  d$ResponseId <- as.character(d$ResponseId); d
}
raw <- bind_rows(keep(df, 1), keep(df_s2, 2))
stopifnot(!anyDuplicated(raw$ResponseId))
num <- function(x) as.numeric(as.character(x))
raw$Captcha_txt <- as.character(raw$Captcha)   # kept as typed: 01_cleaning.Rmd compares the text, so "15." fails
for (v in c("Captcha", "DemRep_C", "nicks", "Progress", "Duration (in seconds)", "Sureness_Pre_1", "Sureness_Post_1", grep("^(ElecRigged|AffPol)", names(raw), value = TRUE))) {
  x <- suppressWarnings(num(raw[[v]])); if (sum(is.na(x)) > sum(is.na(raw[[v]]))) message("note: ", v, ": ", sum(is.na(x)) - sum(is.na(raw[[v]])), " non-numeric entries set to NA"); raw[[v]] <- x }
raw$screenquality <- num(sub("^\\D*(\\d+).*$", "\\1", raw$screenquality))   # first number: "7/10" -> 7 (non-numeric replies -> NA)

# conditions (B): messageType recoded. Cats-and-dogs records that stored the adversarial prompt (survey-flow error, 50 records) stay in their randomized arm
# (ConditionRaw). Condition (B, deviations table row 18) pools the cats-and-dogs arm ("Control") with the adversarial dialogue, because the
# survey-flow error routed that arm through the adversarial dialogue first; it is the condition variable of the primary models.
mt <- raw$messageType
raw$ConditionRaw <- dplyr::case_when(
  mt %in% c("Active", "Chat", "Chat_Act") ~ "Belief-Tailored",
  mt %in% c("Personalized", "Chat_Persnalized", "Personalized-Chat") ~ "Belief & Values-Tailored",
  mt %in% c("Control", "Chat_Ctrl") ~ "Adversarial Dialogue",
  mt == "Chat_CtrlCatsDogs" ~ "Control")
raw$Condition <- ifelse(raw$ConditionRaw == "Control", "Adversarial Dialogue", raw$ConditionRaw)
raw$ConditionChat <- dplyr::case_when(mt %in% c("Active", "Control", "Personalized") ~ "Qualtrics", !is.na(mt) ~ "Chat")

# outcomes: all 0-100 unless noted; ElecRigged_2 items 2 and 3 reverse-coded (6 - x)
score <- function(d, t) {
  g <- sapply(1:3, function(i) d[[paste0("ElecRigged_1_", t, "_", i)]])
  s <- sapply(1:3, function(i) d[[paste0("ElecRigged_2_", t, "_", i)]]); s[, 2:3] <- 6 - s[, 2:3]
  er0 <- d[[paste0("ElecRigged_", t, "_1")]]; m <- function(x) { r <- rowMeans(x, na.rm = TRUE); r[is.nan(r)] <- NA; r }
  er1 <- m(g); er2 <- m(s)
  out <- list(ER0Norm = er0, ER1 = er1, ER2 = er2,
              ER2020 = m(cbind(er0, (s[, 1] - 1) / 4 * 100, (s[, 2] - 1) / 4 * 100)), ER2024 = s[, 3],
              ER = m(cbind((er1 - 1) / 3 * 100, (er2 - 1) / 4 * 100)),
              AffPol = ifelse(d$DemRep_C < 4, d[[paste0("AffPol_", t, "_1")]] - d[[paste0("AffPol_", t, "_2")]],
                              d[[paste0("AffPol_", t, "_2")]] - d[[paste0("AffPol_", t, "_1")]]))
  names(out) <- paste0(names(out), "_", t); out
}
raw <- bind_cols(raw, as.data.frame(score(raw, "Pre")), as.data.frame(score(raw, "Post")))
raw$Sureness_Pre <- raw$Sureness_Pre_1; raw$Sureness_Post <- raw$Sureness_Post_1
outcomes <- c(ER0Norm = "2020 Denialism", Sureness = "Claim Certainty", ER1 = "General Denialism", ER2 = "Specific Denialism",
              ER2020 = "2020 Denialism (aggregate)", ER2024 = "2024 Denialism", ER = "Election Denialism (aggregate)", AffPol = "Affective Polarization")

# ---------------------------------------------------------------- 2. inclusion rules, applied cumulatively
nlp <- read_excel("data/threat_all_statement_nlp.xlsx")
raw$Conspiracy <- nlp$Conspiracy[match(raw$ResponseId, nlp$ResponseId)]
raw$is_consp <- substr(raw$Conspiracy, 1, 1) == "a"
tz <- attr(raw$StartDate, "tzone"); at <- function(x) as.POSIXct(x, tz = if (is.null(tz)) "" else tz)
rules <- list(
  "Started the survey"                                              = rep(TRUE, nrow(raw)),
  "A  not a preview/test response"                                  = raw$DistributionChannel %in% "anonymous",
  "B  panel participant (political party recorded)"                 = !is.na(raw$political_party),
  "B  pilot responses dropped (Study 1 from 31 Jul 2024)"           = !(raw$Study == 1 & raw$StartDate < at("2024-07-31")),
  "A  passed the captcha (typed answer exactly 15)"                = raw$Captcha_txt %in% "15",
  "B  values-screen quality >= 2 (deviation 1)"                     = raw$screenquality >= 2 & !is.na(raw$screenquality),
  "A  Republican-leaning"                                           = raw$DemRep_C >= 4 & !is.na(raw$DemRep_C),
  "A  passed the attention check"                                   = raw$nicks %in% 5,
  "A  baseline 2020 Denialism > 25"                                 = raw$ER0Norm_Pre > 25 & !is.na(raw$ER0Norm_Pre),
  "B  baseline Claim Certainty >= 50 (deviation 8)"                 = raw$Sureness_Pre >= 50 & !is.na(raw$Sureness_Pre),
  "B  initial statement is an election conspiracy (deviation 7)"    = raw$is_consp %in% TRUE)
keepmask <- rep(TRUE, nrow(raw)); flow <- NULL
for (nm in names(rules)) { keepmask <- keepmask & rules[[nm]]; flow <- rbind(flow, data.frame(step = nm, S1 = sum(keepmask & raw$Study == 1), S2 = sum(keepmask & raw$Study == 2))) }
flow$pooled <- flow$S1 + flow$S2
cat("\n== Sample flow (rules applied cumulatively; 10-minute exclusion not applied, deviation 6) ==\n"); print(flow, row.names = FALSE)
# the same steps without the NLP rule = the preregistered-style sample; without the CC rule = 'CC < 50 retained' sample
# preregistered sample (rule A set): screens + baseline 2020 Denialism > 25 + quality >= 2 + the preregistered 10-minute exclusion;
# no Claim Certainty rule, no NLP rule. "CC < 50 retained" sample: every rule except the Claim Certainty one (needs a baseline score).
pre_ok  <- Reduce(`&`, rules[1:9]) & raw$`Duration (in seconds)` > 600 & !is.na(raw$`Duration (in seconds)`)
nocc_ok <- Reduce(`&`, rules[-(length(rules) - 1)]) & !is.na(raw$Sureness_Pre)
fin <- keepmask; d1 <- raw[fin & raw$Study == 1, ]; d2 <- raw[fin & raw$Study == 2, ]

# study date windows used by the author's code: Study 2 = responses from 3 Oct 2024 (responses on 2 Oct would be dropped)
n_oct2 <- sum(fin & raw$Study == 2 & raw$StartDate < at("2024-10-03"))
cat(sprintf("Qualifying Study 2 participants who started before 3 Oct 2024: %d (the cleaning code would drop them)\n", n_oct2))

pre_c <- function(o) c(ER0Norm = "ER0Norm_Pre_center", Sureness = "Sureness_Pre_center", ER1 = "ER1_Pre_center", ER2 = "ER2_Pre_center", ER2020 = "ER2020_Pre_center",
                       ER2024 = "ER2024_Pre_center", ER = "ERNorm_Pre_center", AffPol = "AffPol_Pre_center")[[o]]
mk <- function(d, ref) {                   # factors, within-study centering of baseline scores
  d$ConditionRaw <- relevel(factor(d$ConditionRaw), ref); d$ConditionChat <- relevel(factor(d$ConditionChat), "Chat")
  d$Condition <- relevel(factor(d$Condition), "Adversarial Dialogue")
  for (o in names(outcomes)) d[[pre_c(o)]] <- d[[paste0(o, "_Pre")]] - mean(d[[paste0(o, "_Pre")]], na.rm = TRUE)
  d$CCDieHard <- as.numeric(d$Sureness_Pre == 100); d
}
d1 <- mk(d1, "Adversarial Dialogue"); d2 <- mk(d2, "Control")

# compare the sample itself with the author's clean_dfs.RData
e <- new.env(); load("data/clean_dfs.RData", envir = e)
for (s in list(list("df_consp", d1), list("df_consp_2", d2))) {
  sv <- as.character(e[[s[[1]]]]$ResponseId); me <- s[[2]]$ResponseId
  add("Sample", paste0(s[[1]], ": n"), length(me), length(sv), tol_saved = 0)
  add("Sample", paste0(s[[1]], ": ResponseIds not in saved / saved not in replication"), length(setdiff(me, sv)) + length(setdiff(sv, me)), 0, tol_saved = 0)
}
add("Sample", "pooled n (df_both)", nrow(d1) + nrow(d2), nrow(e$df_both), 1848, tol_saved = 0, tol_typed = 0)
add("Sample", "preregistered sample (screens, ER > 25, quality >= 2, > 10 min), Study 1", sum(pre_ok & raw$Study == 1), saved = 1872, tol_saved = 0)
add("Sample", "preregistered sample (screens, ER > 25, quality >= 2, > 10 min), Study 2", sum(pre_ok & raw$Study == 2), saved = 1134, tol_saved = 0,
    note = "1 respondent typed the captcha answer as '15.': 01_cleaning.Rmd compares the text ('15.' != 15, so Captcha Failed); this script keeps the typed text for the same reason. Not in the analytic sample (no election-conspiracy code)")
add("Sample", "CC < 50 retained, Study 1", sum(nocc_ok & raw$Study == 1), saved = 1241, tol_saved = 0)
add("Sample", "CC < 50 retained, Study 2", sum(nocc_ok & raw$Study == 2), saved = 642, tol_saved = 0)
add("Sample", "CC >= 50 exclusion removes (n, baseline score present and < 50)", sum(raw$Study %in% 1:2 & Reduce(`&`, rules[1:9]) & !is.na(raw$Sureness_Pre) & raw$Sureness_Pre < 50 & rules[[11]]), typed = 35, tol_typed = 0)

# ---------------------------------------------------------------- 3. saved results to compare with
me_ <- readRDS("results/models_effects.rds"); mb_ <- readRDS("results/models_belief_level.rds")
post <- function(o) paste0(o, "_Post")
fit <- function(d, o, rhs, y = post(o)) {   # baseline centered on the participants in the model (within study when pooled), as in R/setup.R
  f <- reformulate(rhs, y); b <- pre_c(o); d <- d[complete.cases(d[all.vars(f)]), ]
  d[[b]] <- d[[b]] - ave(d[[b]], if ("Study" %in% rhs) d$Study else rep(1, nrow(d))); lm(f, data = d)
}
rhs_s <- function(study, o, extra = NULL, cond = "Condition") c(pre_c(o), cond, if (study == 1) "ConditionChat", extra)
compare_models <- function(section, mine, saved, terms = ".") {   # same coefficients, estimates, HC1 SEs and p-values as the saved lm objects
  for (o in names(mine)) {
    a <- hc1_tab(mine[[o]]); b <- hc1_tab(saved[[o]]); j <- merge(a, b, by = "term", suffixes = c("", "_s"), all = TRUE); j <- j[grepl(terms, j$term), ]
    for (i in seq_len(nrow(j))) for (q in c("est", "se", "p")) add(section, paste(o, j$term[i], q), j[[q]][i], j[[paste0(q, "_s")]][i], tol_saved = 1e-4)
  }
}
sv_names <- c(ER0Norm = "ER0Norm_Post", Sureness = "Sureness_Post_1", ER1 = "ER1_Post", ER2 = "ER2_Post", ER2020 = "ER2020_Post", ER2024 = "ER2024_Post", ER = "ER_Post", AffPol = "AffPol_Post")
as_saved <- function(l) { names(l) <- sv_names[names(l)]; l }

# ---------------------------------------------------------------- 4. primary models (both studies, all 8 outcomes)
m1 <- setNames(lapply(names(outcomes), function(o) fit(d1, o, rhs_s(1, o))), names(outcomes))
m2 <- setNames(lapply(names(outcomes), function(o) fit(d2, o, rhs_s(2, o))), names(outcomes))
compare_models("Primary models Study 1", as_saved(m1), me_$primary_s1); compare_models("Primary models Study 2", as_saved(m2), me_$primary_s2)

pk <- function(m, term) hc1_tab(m)[hc1_tab(m)$term == term, ]
BT <- "ConditionBelief-Tailored"; BV <- "ConditionBelief & Values-Tailored"
# Study 2 by randomized arm (preregistered model, cats-and-dogs reference), reported in the text next to the pooled estimates
m2r <- setNames(lapply(names(outcomes), function(o) fit(d2, o, rhs_s(2, o, cond = "ConditionRaw"))), names(outcomes))
compare_models("Study 2 by randomized arm", as_saved(m2r), me_$primary_raw_s2)
BTr <- "ConditionRawBelief-Tailored"; ADr <- "ConditionRawAdversarial Dialogue"
for (o in c("ER0Norm", "Sureness")) {
  nm <- outcomes[[o]]
  t1 <- pk(m1[[o]], BT); t1v <- pk(m1[[o]], BV); t2 <- pk(m2[[o]], BT); t2r <- pk(m2r[[o]], BTr)
  ty <- if (o == "ER0Norm") list(b1 = -3.76, se1 = 1.22, p1 = .002, v_b = -2.45, v_se = 1.16, v_p = .035, b2 = -2.18, se2 = NA, p2 = .085, r_b = -3.33, r_p = .015, d1 = -.20, dv = -.14, d2 = -.10)
        else list(b1 = -3.79, se1 = 1.32, p1 = .004, v_b = NA, v_se = NA, v_p = .064, b2 = -4.19, se2 = NA, p2 = .001, r_b = -3.95, r_p = .003, d1 = -.27, dv = NA, d2 = -.24)
  add("Manuscript: Results", paste("S1 belief-tailored b,", nm), t1$est, typed = ty$b1); add("Manuscript: Results", paste("S1 belief-tailored SE,", nm), t1$se, typed = ty$se1)
  add("Manuscript: Results", paste("S1 belief-tailored p,", nm), t1$p, typed = ty$p1, tol_typed = 0.0006)
  add("Manuscript: Results", paste("S1 values-tailored b,", nm), t1v$est, typed = ty$v_b); add("Manuscript: Results", paste("S1 values-tailored SE,", nm), t1v$se, typed = ty$v_se)
  add("Manuscript: Results", paste("S1 values-tailored p,", nm), t1v$p, typed = ty$v_p, tol_typed = 0.0006)
  add("Manuscript: Results", paste("S2 belief-tailored b,", nm), t2$est, typed = ty$b2); add("Manuscript: Results", paste("S2 belief-tailored SE,", nm), t2$se, typed = ty$se2)
  add("Manuscript: Results", paste("S2 belief-tailored p,", nm), t2$p, typed = ty$p2, tol_typed = 0.0006)
  add("Manuscript: Results", paste("S2 belief-tailored vs cats-and-dogs arm b,", nm), t2r$est, typed = ty$r_b)
  add("Manuscript: Results", paste("S2 belief-tailored vs cats-and-dogs arm p,", nm), t2r$p, typed = ty$r_p, tol_typed = 0.0006)
  # Morris d (pairs of conditions, complete pre-post pairs)
  d_bt <- morris_d(d1, "ConditionRaw", "Belief-Tailored", "Adversarial Dialogue", pre_c(o), post(o))
  d_v  <- morris_d(d1, "ConditionRaw", "Belief & Values-Tailored", "Adversarial Dialogue", pre_c(o), post(o))
  d_2  <- morris_d(d2, "Condition", "Belief-Tailored", "Adversarial Dialogue", pre_c(o), post(o))   # adversarial incl. cats-and-dogs arm
  add("Manuscript: Results", paste("S1 belief-tailored d,", nm), d_bt, typed = ty$d1, tol_typed = 0.006); add("Manuscript: Results", paste("S1 values-tailored d,", nm), d_v, typed = ty$dv, tol_typed = 0.006)
  add("Manuscript: Results", paste("S2 belief-tailored d,", nm), d_2, typed = ty$d2, tol_typed = 0.006)
}
# percentage change (no baseline covariate), in percentage points of baseline
perc <- function(d, o) { p <- (d[[post(o)]] - d[[paste0(o, "_Pre")]]) / d[[paste0(o, "_Pre")]] * 100; p[!is.finite(p)] <- NA; p }
for (s in list(list(1, d1, BT, "ER0Norm", -7.66), list(1, d1, BT, "Sureness", -4.56), list(1, d1, BV, "ER0Norm", -4.89), list(2, d2, BT, "ER0Norm", -3.28), list(2, d2, BT, "Sureness", -4.06))) {
  d <- s[[2]]; d$pc <- perc(d, s[[4]]); m <- lm(reformulate(c("Condition", if (s[[1]] == 1) "ConditionChat"), "pc"), data = d)
  add("Manuscript: Results", sprintf("S%d percent change, %s, %s", s[[1]], s[[4]], sub("Condition", "", s[[3]])), pk(m, s[[3]])$est, typed = s[[5]], tol_typed = 0.006)
}
# Tukey-adjusted pairwise contrasts (three conditions per study)
add("Manuscript: Results", "S1 Tukey values vs adversarial p, 2020 Denialism", tukey_p(m1$ER0Norm, BV, NA), typed = .089, tol_typed = 0.0006)
add("Manuscript: Results", "S1 Tukey belief vs adversarial p, 2020 Denialism", tukey_p(m1$ER0Norm, BT, NA), typed = .006, tol_typed = 0.0006)
add("Manuscript: Results", "S1 Tukey belief vs values p, 2020 Denialism", tukey_p(m1$ER0Norm, BT, BV), typed = .560, tol_typed = 0.0006)
add("Manuscript: Results", "S1 Tukey belief vs values p, Claim Certainty", tukey_p(m1$Sureness, BT, BV), typed = .553, tol_typed = 0.0006)
add("Manuscript: Results", "S2 belief vs adversarial-only arm b, 2020 Denialism (randomized arms)", coef(m2r$ER0Norm)[[BTr]] - coef(m2r$ER0Norm)[[ADr]], typed = -0.91)
others <- unlist(lapply(c(m1[-(1:2)], m2[-(1:2)]), function(m) hc1_tab(m)$p[grepl("^Condition", hc1_tab(m)$term) & !grepl("^ConditionChat", hc1_tab(m)$term)]))
add("Manuscript: Results", "other outcomes: smallest non-significant condition p (typed .066)", min(others[others > .05]), typed = .066, tol_typed = 0.0006)
add("Manuscript: Results", "other outcomes: largest condition p (typed .993)", max(others), typed = .993, tol_typed = 0.0006)
add("Manuscript: Results", "other outcomes: number of significant condition terms (of 6 outcomes x 5 terms)", sum(others < .05), note = "manuscript: 'not consistently significant'")

# ---------------------------------------------------------------- 5. die-hards and moderation
dh_share <- mean(c(d1$CCDieHard, d2$CCDieHard)); add("Die-hards", "share of pooled sample at baseline Claim Certainty = 100", dh_share * 100, typed = 33.06, tol_typed = 0.005)
add("Die-hards", "die-hard n, Study 1 (README / saved n_diehard)", sum(d1$CCDieHard), unname(mb_$n_diehard$s1["1"]), tol_saved = 0)
add("Die-hards", "die-hard n, Study 2", sum(d2$CCDieHard), unname(mb_$n_diehard$s2["1"]), tol_saved = 0)
dh1 <- setNames(lapply(names(outcomes), function(o) fit(d1[d1$CCDieHard == 1, ], o, rhs_s(1, o))), names(outcomes))
dh2 <- setNames(lapply(names(outcomes), function(o) fit(d2[d2$CCDieHard == 1, ], o, rhs_s(2, o))), names(outcomes))
compare_models("Die-hard subgroup, Study 1", as_saved(dh1), mb_$diehard_s1); compare_models("Die-hard subgroup, Study 2", as_saved(dh2), mb_$diehard_s2)
for (s in list(list("S1 die-hard belief-tailored, 2020 Denialism", dh1$ER0Norm, BT, -4.16, .045), list("S1 die-hard values-tailored, 2020 Denialism", dh1$ER0Norm, BV, -3.47, .024),
               list("S1 die-hard belief-tailored, Claim Certainty", dh1$Sureness, BT, -6.10, .004), list("S1 die-hard values-tailored, Claim Certainty", dh1$Sureness, BV, -4.51, .004),
               list("S2 die-hard belief-tailored, 2020 Denialism", dh2$ER0Norm, BT, -2.88, .136), list("S2 die-hard belief-tailored, Claim Certainty", dh2$Sureness, BT, -3.38, .049))) {
  t <- pk(s[[2]], s[[3]]); add("Manuscript: Die-hards", paste(s[[1]], "b"), t$est, typed = s[[4]]); add("Manuscript: Die-hards", paste(s[[1]], "p"), t$p, typed = s[[5]], tol_typed = 0.0006)
}
# condition x die-hard interactions (same specification as the saved models): Study 1, Study 2, pooled (adversarial reference, + interface + study)
di1 <- setNames(lapply(names(outcomes), function(o) fit(d1, o, c(pre_c(o), "Condition * CCDieHard", "ConditionChat"))), names(outcomes))
di2 <- setNames(lapply(names(outcomes), function(o) fit(d2, o, c(pre_c(o), "Condition * CCDieHard"))), names(outcomes))
db <- bind_rows(d1, d2); db$Condition <- relevel(factor(db$Condition), "Adversarial Dialogue"); db$ConditionChat <- factor(db$ConditionChat, c("Qualtrics", "Chat"))
for (o in names(outcomes)) db[[pre_c(o)]] <- db[[paste0(o, "_Pre")]] - ave(db[[paste0(o, "_Pre")]], db$Study, FUN = function(x) mean(x, na.rm = TRUE))
di_b <- setNames(lapply(names(outcomes), function(o) fit(db, o, c(pre_c(o), "Condition * CCDieHard", "ConditionChat", "Study"))), names(outcomes))
compare_models("Condition x die-hard, Study 1", as_saved(di1), mb_$dh_int_s1); compare_models("Condition x die-hard, Study 2", as_saved(di2), mb_$dh_int_s2)
compare_models("Condition x die-hard, pooled", as_saved(di_b), mb_$dh_int_both)
ib <- hc1_tab(di_b$ER0Norm); ic <- hc1_tab(di_b$Sureness)
add("Manuscript: Die-hards", "pooled belief-tailored x die-hard b, 2020 Denialism", ib$est[ib$term == paste0(BT, ":CCDieHard")], typed = -0.94); add("Manuscript: Die-hards", "pooled belief-tailored x die-hard p, 2020 Denialism", ib$p[ib$term == paste0(BT, ":CCDieHard")], typed = .61, tol_typed = 0.006)
add("Manuscript: Die-hards", "pooled belief-tailored x die-hard b, Claim Certainty", ic$est[ic$term == paste0(BT, ":CCDieHard")], typed = -1.70); add("Manuscript: Die-hards", "pooled belief-tailored x die-hard p, Claim Certainty", ic$p[ic$term == paste0(BT, ":CCDieHard")], typed = .36, tol_typed = 0.006)
allp <- function(l) unlist(lapply(l, function(m) { t <- hc1_tab(m); t$p[grepl(":CCDieHard", t$term)] }))
add("Manuscript: Die-hards", "smallest interaction p within Study 1 (typed 'p > .09')", min(allp(di1)), typed = .09, tol_typed = 0.01)
add("Manuscript: Die-hards", "smallest interaction p within Study 2 (typed 'p > .09')", min(allp(di2)) > .09, typed = TRUE, tol_typed = 0)
add("Manuscript: Die-hards", "smallest pooled interaction p, all 8 outcomes (typed 'p >= .21')", min(allp(di_b)), typed = .21, tol_typed = 0.005)
# condition x baseline (continuous) interactions
bi1 <- setNames(lapply(names(outcomes), function(o) fit(d1, o, c(paste0("Condition * ", pre_c(o)), "ConditionChat"))), names(outcomes))
bi2 <- setNames(lapply(names(outcomes), function(o) fit(d2, o, paste0("Condition * ", pre_c(o)))), names(outcomes))
compare_models("Condition x baseline, Study 1", as_saved(bi1), mb_$baseint_s1); compare_models("Condition x baseline, Study 2", as_saved(bi2), mb_$baseint_s2)

# ---------------------------------------------------------------- 6. sensitivity analyses
d1$cell <- ifelse(is.na(d1$ConditionRaw), NA, paste(d1$ConditionRaw, d1$ConditionChat)); d2$cell <- d2$ConditionRaw   # participants without an assigned condition are not in any cell
add("Sample", "participants in the analytic sample without an assigned condition (Study 1)", sum(is.na(d1$ConditionRaw)), note = "counted in the manuscript n but in no model")
add("Sample", "participants in the analytic sample without an assigned condition (Study 2)", sum(is.na(d2$ConditionRaw)))
for (s in list(list("S1", d1, 5, 23.25), list("S2", d2, 2, 0.42))) {
  tb <- table(s[[2]]$cell, is.na(s[[2]]$Sureness_Post)); ct <- suppressWarnings(chisq.test(tb))
  add("Attrition", paste(s[[1]], "chi-square (cells x missing post score)"), unname(ct$statistic), typed = s[[4]], tol_typed = 0.006)
  add("Attrition", paste(s[[1]], "chi-square df"), unname(ct$parameter), typed = s[[3]], tol_typed = 0)
  add("Attrition", paste(s[[1]], "attrition range of per-cell rates, min %"), 100 * min(tb[, 2] / rowSums(tb)), typed = if (s[[1]] == "S1") 3.28 else NA, tol_typed = 0.006)
  add("Attrition", paste(s[[1]], "attrition range of per-cell rates, max %"), 100 * max(tb[, 2] / rowSums(tb)), typed = if (s[[1]] == "S1") 14.81 else NA, tol_typed = 0.006)
}
add("Attrition", "S2 chi-square p", chisq.test(table(d2$cell, is.na(d2$Sureness_Post)))$p.value, typed = .811, tol_typed = 0.0006)
# ITT (baseline carried forward), 10-minute exclusion (applied to the analytic sample), CC < 50 retained, no NLP rule
itt <- function(d, o) { d[[paste0(o, "_Post_itt")]] <- ifelse(is.na(d[[post(o)]]), d[[paste0(o, "_Pre")]], d[[post(o)]]); d }
ittm <- function(d, study) setNames(lapply(names(outcomes), function(o) { d <- itt(d, o); fit(d, o, rhs_s(study, o), y = paste0(o, "_Post_itt")) }), names(outcomes))
as_itt <- function(l) { names(l) <- paste0(sv_names[names(l)], "_itt"); l }
# the saved ITT models enter the baseline uncentered (intercept and baseline rows differ in parametrization only), so condition terms are compared
compare_models("ITT Study 1", as_itt(ittm(d1, 1)), me_$itt_s1, "^Condition[^C]"); compare_models("ITT Study 2", as_itt(ittm(d2, 2)), me_$itt_s2, "^Condition[^C]")
sp1 <- d1[d1[["Duration (in seconds)"]] > 600 & !is.na(d1[["Duration (in seconds)"]]), ]; sp2 <- d2[d2[["Duration (in seconds)"]] > 600 & !is.na(d2[["Duration (in seconds)"]]), ]
add("Sensitivity", "10-minute exclusion n, Study 1", nrow(sp1), me_$n_sample$speed_s1, tol_saved = 0); add("Sensitivity", "10-minute exclusion n, Study 2", nrow(sp2), me_$n_sample$speed_s2, tol_saved = 0)
compare_models("10-minute exclusion Study 1", as_saved(setNames(lapply(names(outcomes), function(o) fit(sp1, o, rhs_s(1, o))), names(outcomes))), me_$speed_s1)
compare_models("10-minute exclusion Study 2", as_saved(setNames(lapply(names(outcomes), function(o) fit(sp2, o, rhs_s(2, o))), names(outcomes))), me_$speed_s2)
nc <- function(study, ref) { d <- mk(raw[nocc_ok & raw$Study == study, ], ref); d }
n1 <- nc(1, "Adversarial Dialogue"); n2 <- nc(2, "Control")
compare_models("CC < 50 retained, Study 1", as_saved(setNames(lapply(names(outcomes), function(o) fit(n1, o, rhs_s(1, o))), names(outcomes))), me_$nocc_s1)
compare_models("CC < 50 retained, Study 2", as_saved(setNames(lapply(names(outcomes), function(o) fit(n2, o, rhs_s(2, o))), names(outcomes))), me_$nocc_s2)
add("Manuscript: Results", "S1 values-tailored p, 2020 Denialism, CC < 50 retained", pk(fit(n1, "ER0Norm", rhs_s(1, "ER0Norm")), BV)$p, typed = .111, tol_typed = 0.0006)
p1 <- mk(raw[pre_ok & raw$Study == 1, ], "Adversarial Dialogue"); p2 <- mk(raw[pre_ok & raw$Study == 2, ], "Control")
p1$ConditionChat <- relevel(p1$ConditionChat, "Qualtrics")
compare_models("No NLP rule Study 1", as_saved(setNames(lapply(names(outcomes), function(o) fit(p1, o, rhs_s(1, o))), names(outcomes))), me_$prereg_s1)
compare_models("No NLP rule Study 2", as_saved(setNames(lapply(names(outcomes), function(o) fit(p2, o, rhs_s(2, o))), names(outcomes))), me_$prereg_s2)
# Lee (2009) bounds, point estimates (the saved table also has Imbens-Manski intervals, not replicated here)
lb <- readRDS("results/lee_bounds.rds")
specs <- list(list(1, d1, "Belief-Tailored", "Adversarial Dialogue", "S1: Belief-Tailored vs. Adversarial"), list(1, d1, "Belief & Values-Tailored", "Adversarial Dialogue", "S1: Belief & Values-Tailored vs. Adversarial"),
              list(1, d1, "Belief & Values-Tailored", "Belief-Tailored", "S1: Belief & Values-Tailored vs. Belief-Tailored"), list(2, d2, "Belief-Tailored", "Adversarial Dialogue", "S2: Belief-Tailored vs. Adversarial"),
              list(2, d2, "Adversarial Dialogue", "Control", "S2: Adversarial vs. Control"), list(2, d2, "Belief-Tailored", "Control", "S2: Belief-Tailored vs. Control"))
excl0 <- 0
for (s in specs) for (o in c("ER0Norm", "Sureness")) {
  d <- s[[2]]; t <- d[d$ConditionRaw %in% s[[3]], ]; c_ <- d[d$ConditionRaw %in% s[[4]], ]   # %in%: == would add NA rows for the unassigned participants
  b <- lee_trim(t[[post(o)]][!is.na(t[[post(o)]])], c_[[post(o)]][!is.na(c_[[post(o)]])], nrow(t), nrow(c_))
  row <- lb[lb$Comparison == s[[5]] & lb$DV == if (o == "ER0Norm") "2020 Denialism (Main)" else "Claim Certainty", ]
  add("Lee bounds", paste(s[[5]], outcomes[[o]], "lower"), b[["lower"]], row$lower, tol_saved = 0.011, note = "whole-observation trimming as in attrition::estimator_trim; exact fractional trimming of the boundary observation moves S2 bounds by up to 0.3"); add("Lee bounds", paste(s[[5]], outcomes[[o]], "upper"), b[["upper"]], row$upper, tol_saved = 0.011)
  if (s[[5]] %in% c("S1: Belief-Tailored vs. Adversarial", "S1: Belief & Values-Tailored vs. Adversarial", "S2: Belief-Tailored vs. Adversarial", "S2: Belief-Tailored vs. Control"))
    excl0 <- excl0 + (b[["lower"]] > 0 || b[["upper"]] < 0)
}
add("Manuscript: Method", "tailored-vs-adversarial/control Lee bounds that exclude zero (of 8)", excl0, typed = 7, tol_typed = 0)

# ---------------------------------------------------------------- 7. conversation features (GPT-coded turns, taken as given)
strategies <- c("Rapport", "Critical_Thinking", "Alternative_Explanations", "Credible_Sources", "Harm", "Stories_Examples", "Encourage_Empathy", "Socratic_Questioning",
                "Conflicting_Evidence", "Expert_Consensus", "Common_Ground", "Psychological_Needs", "Inconsistencies_Fallacies", "Analogies_Metaphors", "Maintaining_Patience", "Offer_Resources")
items <- c(strategies, "ArgumentQuality", "Nuance", "Specificity", "Tone", "EvidenceCount")
nu <- readRDS("data/llm_coding/df_nuance_clearclaim_checkpoint.rds"); nu <- data.frame(ResponseId = nu$ResponseId, round = as.numeric(nu$round), Nuance_cc = as.numeric(nu$Nuance))
turns <- readRDS("data/llm_coding/df_strategy_coded_checkpoint.rds"); turns <- turns[!(turns$parse_error %in% TRUE), ]
turns <- turns[!duplicated(paste(turns$ResponseId, turns$round)), ]; turns$round <- as.numeric(turns$round)
for (v in items) turns[[v]] <- as.numeric(turns[[v]])
turns$Nuance <- nu$Nuance_cc[match(paste(turns$ResponseId, turns$round), paste(nu$ResponseId, nu$round))]
means <- aggregate(turns[, items], list(ResponseId = turns$ResponseId), function(x) mean(x, na.rm = TRUE)); names(means)[-1] <- paste0(items, "_mean")
dp <- merge(db, means, by = "ResponseId", all.x = TRUE)
sv_net <- readRDS("results/strategy_quality_models.rds")$net
for (o in c("ER0Norm", "Sureness")) {
  m <- fit(dp, o, c(pre_c(o), "ConditionRaw", "Study", paste0(items, "_mean"))); tb <- hc1_tab(m)
  oc <- c(ER0Norm = "2020 Denialism", Sureness = "Claim Certainty")[[o]]
  for (it in items) {
    r <- tb[tb$term == paste0(it, "_mean"), ]; s <- sv_net[sv_net$Outcome == oc & sv_net$construct == it, ]
    add("Conversation features", paste(oc, it, "b"), r$est, s$estimate, tol_saved = 1e-4); add("Conversation features", paste(oc, it, "SE"), r$se, s$std.error, tol_saved = 1e-4)
  }
  add("Conversation features", paste(oc, "analytic n"), nobs(m), tol_saved = 1e-4)
}
mt_ <- hc1_tab(fit(dp, "ER0Norm", c(pre_c("ER0Norm"), "ConditionRaw", "Study", paste0(items, "_mean")))); mc_ <- hc1_tab(fit(dp, "Sureness", c(pre_c("Sureness"), "ConditionRaw", "Study", paste0(items, "_mean"))))
g <- function(t, it, q) t[[q]][t$term == paste0(it, "_mean")]
add("Manuscript: Strategies", "Tone b, 2020 Denialism", g(mt_, "Tone", "est"), typed = -4.10); add("Manuscript: Strategies", "Tone SE, 2020 Denialism", g(mt_, "Tone", "se"), typed = 1.07)
add("Manuscript: Strategies", "Tone b, Claim Certainty", g(mc_, "Tone", "est"), typed = -4.36); add("Manuscript: Strategies", "Tone SE, Claim Certainty", g(mc_, "Tone", "se"), typed = 1.12)
add("Manuscript: Strategies", "Argument quality b, 2020 Denialism", g(mt_, "ArgumentQuality", "est"), typed = -1.78); add("Manuscript: Strategies", "Argument quality SE, 2020 Denialism", g(mt_, "ArgumentQuality", "se"), typed = 0.89)
add("Manuscript: Strategies", "Argument quality p, 2020 Denialism", g(mt_, "ArgumentQuality", "p"), typed = .044, tol_typed = 0.0006)
add("Manuscript: Strategies", "Conflicting evidence b, 2020 Denialism", g(mt_, "Conflicting_Evidence", "est"), typed = 1.65); add("Manuscript: Strategies", "Conflicting evidence SE, 2020 Denialism", g(mt_, "Conflicting_Evidence", "se"), typed = 0.43)
add("Manuscript: Strategies", "Conflicting evidence b, Claim Certainty", g(mc_, "Conflicting_Evidence", "est"), typed = 1.12); add("Manuscript: Strategies", "Conflicting evidence p, Claim Certainty", g(mc_, "Conflicting_Evidence", "p"), typed = .019, tol_typed = 0.0006)
add("Manuscript: Strategies", "Nuance b, 2020 Denialism", g(mt_, "Nuance", "est"), typed = 0.81); add("Manuscript: Strategies", "Nuance p, 2020 Denialism", g(mt_, "Nuance", "p"), typed = .005, tol_typed = 0.0006)
add("Manuscript: Strategies", "Nuance b, Claim Certainty", g(mc_, "Nuance", "est"), typed = 0.91); add("Manuscript: Strategies", "Nuance p, Claim Certainty", g(mc_, "Nuance", "p"), typed = .006, tol_typed = 0.0006)

# ---------------------------------------------------------------- 8. report
out <- do.call(rbind, cmp); out$diff_saved <- out$replication - out$saved; out$diff_manuscript <- out$replication - out$manuscript
dir.create("results", showWarnings = FALSE); write.csv(out, "results/replication_comparison.csv", row.names = FALSE)
cat("\n== Replication vs author's saved output vs manuscript ==\n")
print(as.data.frame(out %>% group_by(section) %>% summarise(checks = n(), OK = sum(status == "OK"), diff_saved = sum(status == "DIFF vs saved"), diff_manuscript = sum(status == "DIFF vs manuscript"))), row.names = FALSE)
cat("\nAll differences:\n"); print(as.data.frame(out[out$status != "OK", c("section", "item", "replication", "saved", "manuscript", "status")]), row.names = FALSE, digits = 4)
