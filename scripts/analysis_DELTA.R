# Analysis for the DELTA version of the manuscript
# "Uninflected verb forms as distractors in the maze task"
#
# Run from the root of this folder:  Rscript scripts/analysis_DELTA.R
# Packages: dplyr, tidyr, ggplot2, scales, lme4, emmeans
#
# Experiment 1 is analyzed as in the earlier versions.
# Experiment 2 uses three groups: native readers (NS), VLT-5, and VLT-4+3
# (participants classified at VLT-4 or VLT-3). Participants classified at
# VLT-2 and VLT-1 (n = 9) are not included in the analyses, because these
# groups were too small for reliable estimates. Their descriptive results are
# written to results/exp2_excluded_groups_descriptive.csv.

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(lme4); library(emmeans)
})
dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)
set.seed(20260913)
ctl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 400000))
is_true <- function(x) x %in% c("True", "TRUE", TRUE)

participant_boot_ci <- function(values, reps = 5000L) {
  values <- values[is.finite(values)]
  draws <- replicate(reps, mean(sample(values, length(values), replace = TRUE)))
  c(mean = mean(values), lower = unname(quantile(draws, .025)),
    upper = unname(quantile(draws, .975)))
}
or_row <- function(m, term, label) {
  b <- fixef(m)[term]; se <- sqrt(diag(vcov(m)))[term]
  data.frame(model = label, n_obs = nobs(m), singular = isSingular(m, tol = 1e-4),
             estimate = b, se = se, z = b / se, p = 2 * pnorm(-abs(b / se)),
             odds_ratio = exp(b), or_lower = exp(b - 1.96 * se),
             or_upper = exp(b + 1.96 * se), row.names = NULL)
}

# =====================================================================
# Experiment 1 (unchanged)
# =====================================================================
structure_order <- c("noun phrase", "dative", "question", "third person")
e1_all <- read.csv("csv/exp1_all_frames.csv", stringsAsFactors = FALSE)
e1 <- read.csv("csv/exp1_critical_frame.csv", stringsAsFactors = FALSE)
e1$estrutura <- factor(e1$estrutura, levels = structure_order)
e1_all$estrutura <- factor(e1_all$estrutura, levels = structure_order)
e1$target_type <- factor(ifelse(e1$estrutura == "third person",
                                "third-person items", "comparison items"),
                         levels = c("comparison items", "third-person items"))

exp1_flow <- e1_all |>
  group_by(estrutura) |>
  summarise(initiated = sum(quadro == 1), reached = sum(quadro == 3), .groups = "drop") |>
  left_join(e1 |> group_by(estrutura) |> summarise(correct = sum(acerto), .groups = "drop"),
            by = "estrutura") |>
  mutate(reach_rate = reached / initiated, conditional_accuracy = correct / reached)
write.csv(exp1_flow, "results/exp1_flow.csv", row.names = FALSE)

model_e1 <- glmer(acerto ~ target_type + (1 | participante) + (1 | frase),
                  data = e1, family = binomial, control = ctl)
exp1_emm <- as.data.frame(emmeans(model_e1, ~ target_type, type = "response"))
write.csv(exp1_emm, "results/exp1_model_estimates.csv", row.names = FALSE)
write.csv(or_row(model_e1, "target_typethird-person items", "primary, random intercepts"),
          "results/exp1_odds_ratio.csv", row.names = FALSE)

model_e1_chance <- glmer(acerto ~ 1 + (1 | participante) + (1 | frase),
                         data = filter(e1, estrutura == "third person"),
                         family = binomial, control = ctl)
bc <- fixef(model_e1_chance); sc <- sqrt(diag(vcov(model_e1_chance)))
write.csv(data.frame(model = "third-person items only, intercept", estimate = bc, se = sc,
                     z = bc / sc, p = 2 * pnorm(-abs(bc / sc)), prob = plogis(bc),
                     lower = plogis(bc - 1.96 * sc), upper = plogis(bc + 1.96 * sc)),
          "results/exp1_chance_model.csv", row.names = FALSE)

# robustness: uncorrelated by-participant slope
e1$tt <- ifelse(e1$estrutura == "third person", 0.5, -0.5)
m_e1_sum <- glmer(acerto ~ tt + (1 | participante) + (1 | frase), data = e1,
                  family = binomial, control = ctl)
m_e1_slope <- glmer(acerto ~ tt + (1 | participante) + (0 + tt | participante) + (1 | frase),
                    data = e1, family = binomial, control = ctl)
write.csv(bind_rows(or_row(m_e1_sum, "tt", "random intercepts"),
                    or_row(m_e1_slope, "tt", "uncorrelated by-participant slope")),
          "results/exp1_robustness_slope.csv", row.names = FALSE)
e1_lrt <- anova(m_e1_sum, m_e1_slope)

exp1_segments <- e1_all |>
  filter(quadro <= 4) |>
  group_by(estrutura, quadro) |>
  summarise(accuracy = mean(acerto), observations = n(), .groups = "drop")
write.csv(exp1_segments, "results/exp1_accuracy_by_segment.csv", row.names = FALSE)

fig_e1 <- ggplot(exp1_segments, aes(factor(quadro), accuracy, group = estrutura,
                                    linetype = estrutura, shape = estrutura)) +
  geom_hline(yintercept = .5, linetype = 3, colour = "grey60") +
  geom_line(linewidth = .65, colour = "grey20") +
  geom_point(size = 2.4, fill = "white", colour = "black") +
  scale_shape_manual(values = c(21, 22, 24, 16)) +
  scale_y_continuous(limits = c(0, 1), labels = scales::label_percent()) +
  labs(x = "Segment position", y = "Observed conditional accuracy",
       linetype = "Structure", shape = "Structure") +
  theme_classic(base_size = 11) + theme(legend.position = "bottom")
ggsave("figures/Figure2_exp1_by_segment.png", fig_e1, width = 7.0, height = 4.4, dpi = 600)

# =====================================================================
# Experiment 2 (three groups)
# =====================================================================
group_order <- c("NS", "VLT-5", "VLT-4+3")
condition_order <- c("Target-favored, temporal", "Distractor-favored, temporal",
                     "Distractor-favored, manner")
condition_labels <- c("control" = "Target-favored, temporal",
                      "firstCondition" = "Distractor-favored, temporal",
                      "secondCondition" = "Distractor-favored, manner")
regroup <- function(g) ifelse(g %in% c("VLT-4", "VLT-3"), "VLT-4+3", g)

e2_all_raw <- read.csv("csv/exp2_all_frames.csv", stringsAsFactors = FALSE)
e2_raw <- read.csv("csv/exp2_critical_frame.csv", stringsAsFactors = FALSE)

# descriptive results for the two groups that are not analyzed
excluded <- e2_raw |>
  filter(grupo %in% c("VLT-2", "VLT-1"), frase != "frase1",
         condicao %in% names(condition_labels)) |>
  mutate(condition = condition_labels[condicao]) |>
  group_by(grupo, condition) |>
  summarise(participants = n_distinct(arquivo), reached = n(), correct = sum(acerto),
            accuracy = mean(acerto), .groups = "drop")
write.csv(excluded, "results/exp2_excluded_groups_descriptive.csv", row.names = FALSE)

prep <- function(d) {
  d <- d[d$grupo %in% c("NS", "VLT-5", "VLT-4", "VLT-3"), ]
  d$grupo_original <- d$grupo
  d$grupo <- factor(regroup(d$grupo), levels = group_order)
  d$condition <- factor(condition_labels[d$condicao], levels = condition_order)
  d
}
e2_with_typo <- prep(e2_raw)
e2 <- e2_with_typo[e2_with_typo$frase != "frase1", ]
e2_all <- prep(e2_all_raw[e2_all_raw$frase != "frase1", ])

participants <- e2 |> distinct(arquivo, grupo, grupo_original) |>
  count(grupo, grupo_original, name = "participants")
write.csv(participants, "results/exp2_participants_by_group.csv", row.names = FALSE)

exp2_flow <- e2_all |>
  filter(is_true(alvo)) |>
  group_by(grupo, condition) |>
  summarise(initiated = sum(quadro == 1), reached = sum(quadro == 3),
            correct = sum(quadro == 3 & acerto == 1), .groups = "drop") |>
  mutate(reach_rate = reached / initiated, conditional_accuracy = correct / reached)
write.csv(exp2_flow, "results/exp2_condition_flow.csv", row.names = FALSE)
exp2_reach <- exp2_flow |> group_by(grupo) |>
  summarise(initiated = sum(initiated), reached = sum(reached), .groups = "drop") |>
  mutate(reach_rate = reached / initiated)
exp2_reach_total <- exp2_flow |> summarise(initiated = sum(initiated), reached = sum(reached)) |>
  mutate(reach_rate = reached / initiated)
write.csv(bind_rows(mutate(exp2_reach, grupo = as.character(grupo)),
                    mutate(exp2_reach_total, grupo = "all")),
          "results/exp2_reach.csv", row.names = FALSE)

# primary model: the two distractor-favored sets
competition <- e2 |> filter(condicao != "control")
model_e2 <- glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase),
                  data = competition, family = binomial, control = ctl)
exp2_emm <- emmeans(model_e2, ~ grupo, type = "response")
exp2_pairs <- pairs(emmeans(model_e2, ~ grupo), adjust = "holm")
exp2_pairs_or <- confint(pairs(emmeans(model_e2, ~ grupo), adjust = "holm", type = "response"))
write.csv(as.data.frame(exp2_emm), "results/exp2_model_estimates.csv", row.names = FALSE)
write.csv(as.data.frame(exp2_pairs), "results/exp2_group_contrasts_holm.csv", row.names = FALSE)
write.csv(as.data.frame(exp2_pairs_or), "results/exp2_group_contrasts_odds_ratios.csv", row.names = FALSE)

# participant-level accuracy, bootstrap intervals, individual variation
participant_condition <- e2 |>
  group_by(grupo, arquivo, condition) |>
  summarise(accuracy = mean(acerto), .groups = "drop")
boot_condition <- participant_condition |>
  group_by(grupo, condition) |>
  summarise(stats = list(participant_boot_ci(accuracy)), .groups = "drop") |>
  unnest_wider(stats)
write.csv(boot_condition, "results/exp2_participant_bootstrap.csv", row.names = FALSE)

by_participant <- competition |>
  group_by(grupo, arquivo) |>
  summarise(accuracy = mean(acerto), n_trials = n(), .groups = "drop")
write.csv(by_participant, "results/exp2_participant_accuracy_distractor_favored.csv",
          row.names = FALSE)
write.csv(by_participant |> group_by(grupo) |>
            summarise(min = min(accuracy), median = median(accuracy), max = max(accuracy),
                      below_50 = sum(accuracy < .5), .groups = "drop"),
          "results/exp2_individual_variation.csv", row.names = FALSE)

# filler sentences in which an inflected form was the incorrect option
fill <- bind_rows(
  e2_all |> filter(condicao == "distratorWrongPast", quadro == 4) |>
    mutate(set = "inflected past form as distractor (segment 4)"),
  e2_all |> filter(condicao == "distratorWrongTP", quadro == 3) |>
    mutate(set = "third-person form as distractor (segment 3)")) |>
  group_by(set, grupo) |>
  summarise(reached = n(), correct = sum(acerto), accuracy = mean(acerto), .groups = "drop")
write.csv(fill, "results/exp2_filler_inflected_distractor.csv", row.names = FALSE)

# robustness checks
prim <- competition
pp <- prim |> group_by(grupo, arquivo) |> summarise(acc = mean(acerto), .groups = "drop")
low_native <- pp$arquivo[pp$grupo == "NS" & pp$acc < .5]
sets <- list(
  "primary: misspelled item excluded" = prim,
  "sensitivity: misspelled item retained" = e2_with_typo |> filter(condicao != "control"),
  "sensitivity: pre-marked native file excluded" = prim[!is_true(prim$pre_marked_exclusion), ],
  "sensitivity: native reader below 50% excluded" = prim[!(prim$arquivo %in% low_native), ])
sens <- bind_rows(lapply(names(sets), function(nm) {
  m <- glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase), data = sets[[nm]],
             family = binomial, control = ctl)
  h <- as.data.frame(pairs(emmeans(m, ~ grupo), adjust = "holm"))
  e <- as.data.frame(emmeans(m, ~ grupo, type = "response"))
  bind_rows(data.frame(analysis = nm, singular = isSingular(m, tol = 1e-4), row = "estimate",
                       term = as.character(e$grupo), value = e$prob, lower = e$asymp.LCL,
                       upper = e$asymp.UCL, p_holm = NA),
            data.frame(analysis = nm, singular = isSingular(m, tol = 1e-4), row = "contrast",
                       term = h$contrast, value = h$estimate, lower = NA, upper = NA,
                       p_holm = h$p.value))
}))
m_slope_item <- suppressWarnings(suppressMessages(
  glmer(acerto ~ grupo + (1 | arquivo) + (1 + grupo | frase), data = prim,
        family = binomial, control = ctl)))
h_slope <- as.data.frame(pairs(emmeans(m_slope_item, ~ grupo), adjust = "holm"))
e_slope <- as.data.frame(emmeans(m_slope_item, ~ grupo, type = "response"))
sens <- bind_rows(sens,
  data.frame(analysis = "by-item random slope for group", singular = isSingular(m_slope_item, tol = 1e-4),
             row = "estimate", term = as.character(e_slope$grupo), value = e_slope$prob,
             lower = e_slope$asymp.LCL, upper = e_slope$asymp.UCL, p_holm = NA),
  data.frame(analysis = "by-item random slope for group", singular = isSingular(m_slope_item, tol = 1e-4),
             row = "contrast", term = h_slope$contrast, value = h_slope$estimate,
             lower = NA, upper = NA, p_holm = h_slope$p.value))
write.csv(sens, "results/exp2_robustness.csv", row.names = FALSE)

# figures
fig_e2 <- ggplot(participant_condition, aes(grupo, accuracy, shape = condition)) +
  geom_hline(yintercept = .5, linetype = 3, colour = "grey60") +
  geom_point(position = position_jitterdodge(jitter.width = .12, dodge.width = .62),
             alpha = .32, size = 1.5, colour = "grey35") +
  geom_errorbar(data = boot_condition,
                aes(x = grupo, ymin = lower, ymax = upper, group = condition),
                inherit.aes = FALSE, position = position_dodge(width = .62),
                width = .10, linewidth = .5, colour = "black") +
  geom_point(data = boot_condition,
             aes(x = grupo, y = mean, group = condition, shape = condition),
             inherit.aes = FALSE, position = position_dodge(width = .62), size = 2.6,
             fill = "white", colour = "black") +
  scale_shape_manual(values = c(16, 17, 15)) +
  scale_y_continuous(limits = c(0, 1.02), labels = scales::label_percent()) +
  labs(x = "Group", y = "Participant-level conditional accuracy", shape = "Item set") +
  theme_classic(base_size = 11) + theme(legend.position = "bottom")
ggsave("figures/Figure3_exp2_accuracy.png", fig_e2, width = 8.0, height = 4.8, dpi = 600)

set.seed(1)
fig_e2_part <- ggplot(by_participant, aes(x = grupo, y = accuracy)) +
  geom_hline(yintercept = 0.5, linetype = "dotted", colour = "grey50") +
  geom_boxplot(width = 0.55, fill = "grey88", colour = "black", outlier.shape = NA) +
  geom_jitter(width = 0.12, height = 0, size = 1.6, alpha = 0.6, colour = "grey20") +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent_format(accuracy = 1)) +
  labs(x = "Group", y = "Participant-level conditional accuracy") +
  theme_classic(base_size = 12)
ggsave("figures/Figure4_exp2_by_participant.png", fig_e2_part, width = 7.0, height = 4.4, dpi = 600)

# diagnostics, summaries, session information
models <- list(exp1_target_type = model_e1, exp1_chance = model_e1_chance,
               exp1_uncorrelated_slope = m_e1_slope, exp2_primary = model_e2,
               exp2_by_item_slope = m_slope_item)
diag <- bind_rows(lapply(names(models), function(nm) {
  m <- models[[nm]]; msg <- m@optinfo$conv$lme4$messages
  data.frame(model = nm, observations = nobs(m), singular = isSingular(m, tol = 1e-4),
             convergence_message = if (is.null(msg)) "none" else paste(msg, collapse = " | "))
}))
write.csv(diag, "results/model_diagnostics.csv", row.names = FALSE)

sink("results/model_summaries.txt")
cat(R.version.string, "\n")
cat("\nExperiment 1 target-type model:\n"); print(summary(model_e1))
cat("\nExperiment 1 estimates:\n"); print(exp1_emm)
cat("\nExperiment 1 third-person-only model:\n"); print(summary(model_e1_chance))
cat("\nExperiment 1 likelihood-ratio test, intercepts vs uncorrelated slope:\n"); print(e1_lrt)
cat("\nExperiment 2 primary model (NS, VLT-5, VLT-4+3):\n"); print(summary(model_e2))
cat("\nExperiment 2 estimated probabilities:\n"); print(exp2_emm)
cat("\nExperiment 2 Holm-adjusted contrasts (log odds):\n"); print(exp2_pairs)
cat("\nExperiment 2 contrasts as odds ratios:\n"); print(exp2_pairs_or)
cat("\nExperiment 2 by-item slope model variance components:\n"); print(VarCorr(m_slope_item))
cat("\nNative reader below 50% (used in one sensitivity check):", low_native, "\n")
cat("\nModel diagnostics:\n"); print(diag)
sink()
sink("results/session_info.txt"); print(sessionInfo()); sink()
message("Done. See results/ and figures/.")
