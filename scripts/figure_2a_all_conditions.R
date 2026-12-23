# Figure 2a: conditions, 95% CIs, and significant pairwise brackets.
#
# Condition variable: "Condition" (default; main text) pools Study 2's cats-and-dogs arm with the adversarial
# dialogue; "ConditionRaw" shows every randomized arm (Study 2 cats-and-dogs separately). Choose with
#   FIG2A_CONDITION=ConditionRaw Rscript --vanilla scripts/figure_2a_all_conditions.R
# The ConditionRaw version is written only to the prototype folder (suffix -raw), not to results/fig_2a.rds.
#
# Run from the repository root:
#   Rscript --vanilla scripts/figure_2a_all_conditions.R
# Also works via source() or Rscript from another working directory.
#
# Reads existing models and participant data; does not refit models.
# Output: results/fig_2a.rds (Figure 2 panel a, assembled with panel b in 06),
# plus previews, all pairwise tests and the note in
# figures/_intermediate/prototypes/fig2a-all-conditions/
#
# Points show estimated marginal post-conversation means minus the same
# study/outcome-specific baseline mean. Thus each panel shows adjusted change
# from a common baseline, rather than unadjusted within-arm change scores.
# Study 1 marginal means average equally over the two interfaces.
# Point error bars: pointwise HC1 95% CIs for the adjusted means/change.
# Brackets: ALL pairwise condition tests, Tukey-adjusted within study x outcome;
# only p < .05 brackets are drawn. No between-study comparisons are tested.
# Two coord_flip() panels show the outcomes; study-specific points are overlaid.
# Study 1 uses circles/solid brackets; Study 2 uses squares/dashed brackets.
# Figure notes are written to figure-note.txt rather than drawn on the figure.

suppressPackageStartupMessages({
  library(ggplot2)
  library(emmeans)
  library(sandwich)
})

find_project_root <- function() {
  file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  invoked_file <- if (length(file_arg)) sub("^--file=", "", file_arg[1]) else ""
  source_files <- as.character(unlist(lapply(sys.frames(), function(x) {
    if (!is.null(x$ofile)) as.character(x$ofile) else NULL
  })))
  starts <- c(if (nzchar(invoked_file)) dirname(invoked_file),
              dirname(source_files), getwd())
  for (start in unique(starts)) {
    path <- normalizePath(start, mustWork = FALSE)
    repeat {
      if (file.exists(file.path(path, ".here")) &&
          file.exists(file.path(path, "results", "models_effects.rds"))) return(path)
      parent <- dirname(path)
      if (identical(parent, path)) break
      path <- parent
    }
  }
  stop("Cannot find the project root (.here and results/models_effects.rds).")
}

root <- find_project_root()
cond_var <- Sys.getenv("FIG2A_CONDITION", "Condition")
stopifnot(cond_var %in% c("Condition", "ConditionRaw"))
is_raw <- cond_var == "ConditionRaw"
sfx <- if (is_raw) "-raw" else ""
out_dir <- file.path(root, "figures", "_intermediate", "prototypes", "fig2a-all-conditions")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
models <- readRDS(file.path(root, "results", "models_effects.rds"))
data_env <- new.env(parent = baseenv())
load(file.path(root, "data", "clean_dfs.RData"), envir = data_env)

outcomes <- data.frame(
  post = c("ER0Norm_Post", "Sureness_Post_1"),
  pre = c("ER0Norm_Pre", "Sureness_Pre_1"),
  centered = c("ER0Norm_Pre_center", "Sureness_Pre_center"),
  label = c("2020 Denialism", "Claim Certainty"),
  stringsAsFactors = FALSE
)
condition_order <- c("Belief-Tailored", "Belief & Values-Tailored",
                     "Adversarial Dialogue", if (is_raw) "Control")
condition_colors <- c(
  "Belief-Tailored" = "#4158A6",
  "Belief & Values-Tailored" = "#6A8E7F",
  "Adversarial Dialogue" = "#A64521",
  "Control" = "#8A9BA8"
)
condition_labels <- c(
  "Belief-Tailored" = "Belief-Tailored",
  "Belief & Values-Tailored" = "Belief & Values-Tailored",
  "Adversarial Dialogue" = "Adversarial Dialogue",
  "Control" = "Cats-and-Dogs"
)
display_condition <- function(x) {
  ifelse(x == "Control", "Cats-and-Dogs", x)
}
stars <- function(p) {
  ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", "")))
}
parse_contrast <- function(x) {
  parts <- strsplit(gsub("[()]", "", x), " - ", fixed = TRUE)[[1]]
  if (length(parts) != 2 || !all(parts %in% condition_order)) {
    stop("Unexpected pairwise condition label: ", x)
  }
  parts
}

point_rows <- contrast_rows <- list()
panel_levels <- character()
for (study in 1:2) {
  data <- as.data.frame(data_env[[c("df_consp", "df_consp_2")[study]]])
  for (j in seq_len(nrow(outcomes))) {
    outcome <- outcomes[j, ]
    fit <- models[[paste0(if (is_raw) "primary_raw_s" else "primary_s", study)]][[outcome$post]]
    mf <- model.frame(fit)
    used_vars <- all.vars(formula(fit))
    complete <- stats::complete.cases(data[used_vars])
    observed <- data[complete, , drop = FALSE]
    # Guard against pairing current participant rows with stale saved models.
    if (nrow(observed) != nobs(fit) ||
        !isTRUE(all.equal(as.numeric(observed[[outcome$post]]),
                          as.numeric(model.response(mf)), check.attributes = FALSE)) ||
        !identical(as.character(observed[[cond_var]]),
                   as.character(mf[[cond_var]]))) {
      stop("Saved model and participant data do not agree for Study ", study,
           ", ", outcome$label, ". Regenerate results/models_effects.rds first.")
    }
    baseline_mean <- mean(observed[[outcome$pre]])
    baseline_at <- setNames(list(mean(mf[[outcome$centered]])), outcome$centered)
    emm <- emmeans::emmeans(
      fit, specs = cond_var, at = baseline_at,
      weights = "equal", vcov. = sandwich::vcovHC(fit, type = "HC1")
    )
    means <- as.data.frame(summary(emm, infer = c(TRUE, FALSE),
                                   level = .95, adjust = "none"))
    comparisons <- as.data.frame(summary(
      emmeans::contrast(emm, method = "pairwise", adjust = "tukey"),
      infer = c(TRUE, TRUE), level = .95, adjust = "tukey"
    ))
    # Reconcile all pairwise estimates and adjusted p-values with saved output.
    saved <- models[[if (is_raw) "emm_raw" else "emm"]][[paste0("s", study)]]
    saved <- saved[saved$outcome == outcome$post, , drop = FALSE]
    match_saved <- match(comparisons$contrast, saved$contrast)
    if (anyNA(match_saved) ||
        max(abs(comparisons$estimate - saved$estimate[match_saved])) > 1e-7 ||
        max(abs(comparisons$p.value - saved$adj.p.value[match_saved])) > 1e-7) {
      stop("Recomputed pairwise tests differ from saved output for Study ", study,
           ", ", outcome$label, ". Check the model/contrast versions.")
    }
    panel <- paste0("Study ", study, "  |  ", outcome$label)
    panel_levels <- c(panel_levels, panel)
    local_order <- condition_order[condition_order %in% means[[cond_var]]]
    point_rows[[length(point_rows) + 1]] <- data.frame(
      Study = study, Outcome = outcome$label, Panel = panel,
      Condition = as.character(means[[cond_var]]),
      Adjusted_post = means$emmean, Baseline_mean = baseline_mean,
      Change = means$emmean - baseline_mean,
      CI_low = means$lower.CL - baseline_mean,
      CI_high = means$upper.CL - baseline_mean,
      SE = means$SE, df = means$df, N_model = nobs(fit),
      N_condition = as.integer(table(factor(observed[[cond_var]],
                                            levels = means[[cond_var]]))),
      stringsAsFactors = FALSE
    )
    groups <- t(vapply(comparisons$contrast, parse_contrast, character(2)))
    contrast_rows[[length(contrast_rows) + 1]] <- data.frame(
      Study = study, Outcome = outcome$label, Panel = panel,
      Contrast = comparisons$contrast,
      Condition1 = groups[, 1], Condition2 = groups[, 2],
      x1 = match(groups[, 1], local_order), x2 = match(groups[, 2], local_order),
      Difference = comparisons$estimate, SE = comparisons$SE, df = comparisons$df,
      CI_low_Tukey = comparisons$lower.CL, CI_high_Tukey = comparisons$upper.CL,
      p_Tukey = comparisons$p.value, Stars = stars(comparisons$p.value),
      stringsAsFactors = FALSE
    )
  }
}

points <- do.call(rbind, point_rows)
contrasts <- do.call(rbind, contrast_rows)
significant <- contrasts[contrasts$p_Tukey < .05, , drop = FALSE]
points$Panel <- factor(points$Panel, levels = panel_levels)
points$Condition <- factor(points$Condition, levels = condition_order)
significant$Panel <- factor(significant$Panel, levels = panel_levels)

# Share one condition axis across the two outcome panels. Explicit offsets let
# each bracket end at the point for its own study, rather than the condition's
# row center. Conditions present in one study only stay centered on their row.
condition_position <- setNames(rev(seq_along(condition_order)), condition_order)
studies_per_condition <- vapply(split(points$Study, points$Condition),
                                function(x) length(unique(x)), integer(1))
points$Position <- unname(condition_position[as.character(points$Condition)]) +
  ifelse(studies_per_condition[as.character(points$Condition)] > 1,
         ifelse(points$Study == 1, .11, -.11), 0)
points$Outcome <- factor(points$Outcome, levels = outcomes$label)
points$StudyLabel <- factor(paste("Study", points$Study), levels = c("Study 1", "Study 2"))
significant$Outcome <- factor(significant$Outcome, levels = outcomes$label)
significant$StudyLabel <- factor(paste("Study", significant$Study),
                                  levels = c("Study 1", "Study 2"))
point_key <- function(study, outcome, condition) paste(study, outcome, condition, sep = "|")
keys <- point_key(points$Study, points$Outcome, points$Condition)
significant$From <- points$Position[match(
  point_key(significant$Study, significant$Outcome, significant$Condition1), keys)]
significant$To <- points$Position[match(
  point_key(significant$Study, significant$Outcome, significant$Condition2), keys)]
stopifnot(!anyNA(significant$From), !anyNA(significant$To))

# After coord_flip(), these brackets sit to the right of the plotted CIs.
# Shorter comparisons are nearer the data, with room for a star beside each.
step <- 1.3
significant$height <- NA_real_
for (outcome in outcomes$label) {
  idx <- which(significant$Outcome == outcome)
  idx <- idx[order(abs(significant$To[idx] - significant$From[idx]),
                   significant$Study[idx])]
  if (length(idx)) {
    significant$height[idx] <- max(c(points$CI_high[points$Outcome == outcome], 0)) +
      .75 + (seq_along(idx) - 1) * step
  }
}
top <- max(c(points$CI_high, significant$height, 0)) + .9
bottom <- min(c(points$CI_low, 0)) - .5

# Retained for the separate text note only; no note is drawn on the figure.
caption <- paste(
  "Points show ANCOVA-adjusted change from baseline, with pointwise HC1 robust 95% CIs.",
  "Brackets: Tukey-adjusted pairwise tests within each study and outcome; * p < .05, ** p < .01, *** p < .001.",
  "Study 1: circles and solid brackets. Study 2: squares and dashed brackets.",
  if (is_raw) "Only significant pairs are marked. Study 2 Cats-and-Dogs participants received adversarial dialogue first."
  else "Only significant pairs are marked. Study 2 Adversarial Dialogue includes the cats-and-dogs arm, which received the adversarial dialogue first.",
  sep = "\n"
)

fig <- ggplot(points, aes(x = Position, y = Change, color = Condition)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey70", linewidth = .5) +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high), width = .07, linewidth = .8) +
  geom_point(aes(shape = StudyLabel), size = 3.2) +
  geom_segment(data = significant,
               aes(x = From, xend = To, y = height, yend = height, linetype = StudyLabel),
               inherit.aes = FALSE, linewidth = .5, color = "grey25") +
  geom_segment(data = significant,
               aes(x = From, xend = From, y = height - .18, yend = height,
                   linetype = StudyLabel),
               inherit.aes = FALSE, linewidth = .5, color = "grey25") +
  geom_segment(data = significant,
               aes(x = To, xend = To, y = height - .18, yend = height,
                   linetype = StudyLabel),
               inherit.aes = FALSE, linewidth = .5, color = "grey25") +
  geom_text(data = significant,
            aes(x = (From + To) / 2, y = height + .25, label = Stars),
            inherit.aes = FALSE, size = 4.0, color = "grey15", hjust = 0) +
  facet_wrap(~ Outcome, nrow = 1) +
  scale_color_manual(values = condition_colors, guide = "none") +
  scale_shape_manual(name = NULL, values = c("Study 1" = 16, "Study 2" = 15)) +
  scale_linetype_manual(name = NULL, values = c("Study 1" = "solid", "Study 2" = "dashed")) +
  scale_x_continuous(breaks = seq_along(condition_order),
                     labels = unname(condition_labels[rev(condition_order)]),
                     expand = expansion(add = 0)) +
  scale_y_continuous(breaks = seq(-10, 12, 2),
                     expand = expansion(mult = c(.01, .02))) +
  coord_flip(xlim = c(.55, length(condition_order) + .45), ylim = c(bottom, top), clip = "off") +
  labs(x = NULL, y = "Adjusted change from baseline (points)") +
  guides(shape = guide_legend(override.aes = list(
    colour = "grey25", shape = c(16, 15), linetype = c("solid", "dashed")
  ))) +
  theme_classic(base_size = 11, base_family = "sans") +
  theme(
    strip.background = element_rect(fill = "grey96", color = "grey65", linewidth = .4),
    strip.text = element_text(size = 10.5, margin = margin(6, 3, 6, 3)),
    axis.text.y = element_text(size = 10, lineheight = .95, margin = margin(r = 7)),
    axis.title.x = element_text(size = 10.5, margin = margin(t = 8)),
    panel.spacing = grid::unit(1.5, "lines"),
    legend.position = "top", legend.key.width = grid::unit(2.2, "lines"),
    legend.text = element_text(size = 10), plot.margin = margin(8, 10, 8, 8)
  )

png_device <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
ggsave(file.path(out_dir, paste0("fig2a-all-conditions", sfx, ".png")), fig,
       width = 10.2, height = 4.6, units = "in", dpi = 300, bg = "white", device = png_device)
ggsave(file.path(out_dir, paste0("fig2a-all-conditions", sfx, ".pdf")), fig,
       width = 10.2, height = 4.6, units = "in", device = grDevices::pdf,
       useDingbats = FALSE)
saveRDS(fig, file.path(out_dir, paste0("fig2a-all-conditions", sfx, ".rds")))
if (!is_raw) saveRDS(fig, file.path(root, "results", "fig_2a.rds"))   # panel a of fig-main-results.png (assembled in 06)

# Retain every test, including nonsignificant tests omitted from the drawing.
point_export <- points
point_export$Condition <- display_condition(as.character(point_export$Condition))
contrast_export <- contrasts
contrast_export$Contrast <- gsub("Control", "Cats-and-Dogs", contrast_export$Contrast, fixed = TRUE)
contrast_export$Condition1 <- display_condition(contrast_export$Condition1)
contrast_export$Condition2 <- display_condition(contrast_export$Condition2)
write.csv(point_export, file.path(out_dir, paste0("adjusted-means", sfx, ".csv")), row.names = FALSE)
write.csv(contrast_export, file.path(out_dir, paste0("pairwise-contrasts", sfx, ".csv")), row.names = FALSE)
writeLines(c(
  "Alternative Figure 2a: adjusted changes and significant pairwise comparisons.",
  "",
  "Each point is an estimated marginal post-conversation mean minus the common",
  "baseline mean for that study/outcome's complete-case model sample. Baseline",
  "is fixed at that sample's mean; Study 1 averages equally across interfaces.",
  "The plotted CIs describe adjusted condition means, not pairwise contrasts.",
  "Brackets use HC1 robust ANCOVA contrasts with Tukey correction over all",
  "condition pairs per study/outcome. Pairwise Tukey CIs and every adjusted p-value",
  "are retained in pairwise-contrasts.csv. No across-study tests are drawn.",
  "",
  caption
), file.path(out_dir, paste0("figure-note", sfx, ".txt")))

cat("Saved alternative figure to:\n", out_dir, "\n\n", sep = "")
cat("Significant Tukey-adjusted within-study comparisons:\n")
shown <- contrast_export[contrast_export$p_Tukey < .05,
                          c("Study", "Outcome", "Contrast", "p_Tukey", "Stars")]
print(shown, row.names = FALSE, digits = 4)
if (interactive()) print(fig)
