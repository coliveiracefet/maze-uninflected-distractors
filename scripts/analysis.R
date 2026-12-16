# =============================================================================
# Uninflected verb forms as distractors in the maze task
# Analysis script: reproduces every table, figure and statistic in the paper
# =============================================================================
#
# HOW TO RUN
#   RStudio: open this file, set the working directory to the repository root
#            (Session > Set Working Directory > Choose Directory), then Source.
#   Terminal: Rscript scripts/analysis.R   (from the repository root)
#
# PACKAGES: dplyr, ggplot2, lme4, emmeans, performance, sjPlot
#   install.packages(c("dplyr", "ggplot2", "lme4", "emmeans", "performance", "sjPlot"))
#
# The reported analyses were run in RStudio 2026.11.1+204 with R 4.6.0,
# lme4 2.0-1, emmeans 2.0.3 and performance 0.16.0.
#
# OUTPUT
#   results/key_numbers.txt  every number reported in the text, in the order of the paper
#   results/table*.csv/html  Tables 1 to 5 and 7 of the paper
#   results/models.txt       model summaries and likelihood-ratio tests
#   figures/figure2_exp2_by_participant.png
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(lme4); library(emmeans)
  library(performance); library(sjPlot)
})
dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# Optimizer settings used for every model
ctl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 4e5))

# Helpers ---------------------------------------------------------------------
pct <- function(x) sprintf("%.1f%%", 100 * x)
p3  <- function(p) ifelse(p < .001, "p < .001", paste("p =", sub("^0", "", sprintf("%.3f", p))))
# Odds ratio, 95% CI and p value of one fixed effect
or_ci <- function(m, term) {
  b <- fixef(m)[[term]]; se <- sqrt(diag(vcov(m)))[[term]]
  c(OR = exp(b), lower = exp(b - 1.96 * se), upper = exp(b + 1.96 * se),
    p = 2 * pnorm(-abs(b / se)))
}
# Likelihood-ratio test as text: chi2(df) = x, p = y
lrt_text <- function(small, big) {
  a <- anova(small, big)
  sprintf("chi2(%d) = %.2f, %s", a$Df[2], a$Chisq[2], p3(a[["Pr(>Chisq)"]][2]))
}
# Text file with the numbers reported in the paper
key <- "results/key_numbers.txt"
cat("Key numbers reported in the paper\n", file = key)
say <- function(...) cat(..., "\n", sep = "", file = key, append = TRUE)
# Model summaries
log_file <- "results/models.txt"
cat(R.version.string, "\n", file = log_file)
log_print <- function(title, x) {
  cat("\n=====", title, "=====\n", file = log_file, append = TRUE)
  capture.output(print(x), file = log_file, append = TRUE)
}


# =============================================================================
# EXPERIMENT 1: beginning learners, third-person {-s}
# =============================================================================
# Data: one row per displayed segment (all_frames) or per critical segment
# (critical_frame). acerto = 1 correct, 0 error.
# Only the 124 participants with a VLT classification are analyzed (of 143).
vlt <- read.csv("csv/exp1_vlt_levels.csv", stringsAsFactors = FALSE)
classified <- vlt$participante[!is.na(vlt$vlt_level) & vlt$vlt_level != "NA"]

structures <- c("noun phrase", "dative", "question", "third person")
e1_frames <- read.csv("csv/exp1_all_frames.csv", stringsAsFactors = FALSE) |>
  filter(participante %in% classified) |>
  mutate(estrutura = factor(estrutura, levels = structures))
e1 <- read.csv("csv/exp1_critical_frame.csv", stringsAsFactors = FALSE) |>
  filter(participante %in% classified) |>
  mutate(estrutura = factor(estrutura, levels = structures),
         # item type, centered: -0.5 comparison items, 0.5 third-person items
         tt = ifelse(estrutura == "third person", 0.5, -0.5)) |>
  left_join(vlt, by = "participante")

say("\nEXPERIMENT 1")
say("Participants analyzed: ", n_distinct(e1$participante))
say("VLT levels: ", paste(names(table(e1 |> distinct(participante, vlt_level) |> pull(vlt_level))),
                          table(e1 |> distinct(participante, vlt_level) |> pull(vlt_level)),
                          sep = " = ", collapse = ", "))

# Table 1: sentences initiated, reaching the third segment, conditional accuracy
table1 <- e1_frames |>
  group_by(estrutura) |>
  summarise(initiated = sum(quadro == 1), reached = sum(quadro == 3), .groups = "drop") |>
  left_join(e1 |> group_by(estrutura) |> summarise(correct = sum(acerto)), by = "estrutura") |>
  mutate(reach_rate = reached / initiated, conditional_accuracy = correct / reached)
write.csv(table1, "results/table1_exp1_flow.csv", row.names = FALSE)

third <- table1[table1$estrutura == "third person", ]
say("Table 1: ", paste0(table1$estrutura, " ", pct(table1$conditional_accuracy), collapse = "; "))
say("Third person: ", pct(1 - third$conditional_accuracy), " of the trials that reached the verb ended there; ",
    pct(third$correct / third$initiated), " of the initiated sentences continued beyond it")

# Accuracy at the first segment, where errors did not end the sentence
seg1 <- e1_frames |> filter(quadro == 1) |> group_by(estrutura) |> summarise(acc = mean(acerto))
say("First segment accuracy: ", pct(min(seg1$acc)), " to ", pct(max(seg1$acc)))

# Table 2, upper panel: item type --------------------------------------------
# Random effects start maximal (correlated by-participant slope). That model is
# singular, so the correlation is removed. The uncorrelated slope is kept
# because it improves on random intercepts only.
m1_max   <- glmer(acerto ~ tt + (1 + tt | participante) + (1 | frase),
                  data = e1, family = binomial, control = ctl)
m1       <- glmer(acerto ~ tt + (1 | participante) + (0 + tt | participante) + (1 | frase),
                  data = e1, family = binomial, control = ctl)            # final model
m1_int   <- glmer(acerto ~ tt + (1 | participante) + (1 | frase),
                  data = e1, family = binomial, control = ctl)

o1 <- or_ci(m1, "tt")
o1_int <- or_ci(m1_int, "tt")
probs1 <- as.data.frame(emmeans(m1, ~ tt, at = list(tt = c(-0.5, 0.5)), type = "response"))
say("Maximal model singular: ", isSingular(m1_max, tol = 1e-4))
say("Uncorrelated slope vs intercepts only: ", lrt_text(m1_int, m1))
say("Final model: OR = ", sprintf("%.2f [%.2f, %.2f]", o1[1], o1[2], o1[3]), ", ", p3(o1[4]))
say("Estimated probabilities: comparison ", sprintf("%.3f", probs1$prob[1]),
    ", third person ", sprintf("%.3f", probs1$prob[2]))
say("Random intercepts only: OR = ", sprintf("%.2f", o1_int[1]), ", ", p3(o1_int[4]))

# Table 2, lower panel: third-person items against chance -------------------
# Intercept-only model; an odds ratio of 1 (probability .50) is chance.
m1_chance <- glmer(acerto ~ 1 + (1 | participante) + (1 | frase),
                   data = filter(e1, estrutura == "third person"),
                   family = binomial, control = ctl)
oc <- or_ci(m1_chance, "(Intercept)")
say("Third person vs chance: OR = ", sprintf("%.2f [%.2f, %.2f]", oc[1], oc[2], oc[3]),
    ", ", p3(oc[4]), ", probability ", sprintf("%.3f", oc[1] / (1 + oc[1])))

tab_model(m1, m1_chance,
          dv.labels = c("All items", "Third-person items only"),
          pred.labels = c("(Intercept)", "Item type (third person vs. comparison)"),
          string.pred = "Predictor", string.est = "Odds ratio", string.ci = "95% CI",
          digits = 2, p.style = "numeric",
          title = "Table 2. Experiment 1: Logistic mixed-effects models of accuracy at the third segment",
          file = "results/table2_exp1_models.html")

# Table 3 and exploratory model: vocabulary group ---------------------------
e1 <- e1 |> mutate(item = ifelse(tt > 0, "third person", "comparison"))
table3 <- e1 |>
  group_by(vlt_group_descriptive, item) |>
  summarise(participants = n_distinct(participante), correct = sum(acerto),
            trials = n(), accuracy = mean(acerto), .groups = "drop")
write.csv(table3, "results/table3_exp1_vocabulary.csv", row.names = FALSE)

# Model groups: VLT-0 and VLT-1+ (VLT-1 and VLT-3-4 are too small on their own)
e1$grp <- factor(e1$vlt_group_model, levels = c("VLT-0", "VLT-1+"))
m1v  <- glmer(acerto ~ tt * grp + (1 | participante) + (0 + tt | participante) + (1 | frase),
              data = e1, family = binomial, control = ctl)
m1v0 <- update(m1v, . ~ . - tt:grp)    # same model without the interaction
within <- as.data.frame(pairs(emmeans(m1v, ~ tt | grp, at = list(tt = c(0.5, -0.5))),
                              adjust = "holm"))
m1v_chance <- glmer(acerto ~ 0 + grp + (1 | participante) + (1 | frase),
                    data = filter(e1, item == "third person"),
                    family = binomial, control = ctl)
cg <- summary(m1v_chance)$coefficients
say("VLT-1+ n = ", n_distinct(e1$participante[e1$grp == "VLT-1+"]))
say("Interaction vocabulary group x item type: ", lrt_text(m1v0, m1v))
say("Third person vs comparison within groups (Holm p): ",
    paste0(within$grp, " ", p3(within$p.value), collapse = "; "))
say("Third person vs chance by group: ",
    paste0(levels(e1$grp), " ", sprintf("%.3f", plogis(cg[, 1])), ", ", p3(cg[, 4]), collapse = "; "))


# =============================================================================
# EXPERIMENT 2: native readers and L2 users, regular past {-ed}
# =============================================================================
# Groups: NS, VLT-5 and VLT-4+3 (VLT-4 and VLT-3 combined). The nine
# participants at VLT-2 and VLT-1 are too few to form groups and are not analyzed.
# The target item with a misspelled option (frase1) is excluded.
groups <- c("NS", "VLT-5", "VLT-4+3")
sets <- c(control = "Target-favored, temporal",
          firstCondition = "Distractor-favored, temporal",
          secondCondition = "Distractor-favored, manner")
prep <- function(d) d |>
  filter(grupo %in% c("NS", "VLT-5", "VLT-4", "VLT-3")) |>
  mutate(grupo = factor(ifelse(grupo %in% c("VLT-4", "VLT-3"), "VLT-4+3", grupo), levels = groups))

e2_frames <- read.csv("csv/exp2_all_frames.csv", stringsAsFactors = FALSE) |>
  filter(frase != "frase1") |> prep()
e2_all_items <- read.csv("csv/exp2_critical_frame.csv", stringsAsFactors = FALSE) |> prep()
e2 <- e2_all_items |> filter(frase != "frase1") |>
  mutate(set = factor(sets[condicao], levels = sets))

say("\nEXPERIMENT 2")
say("Participants: ", paste(groups, table(distinct(e2, arquivo, grupo)$grupo), sep = " = ", collapse = ", "))

# Proportion of target sentences that reached the critical verb
targets <- e2_frames |> filter(alvo %in% c("True", "TRUE", TRUE))
reach <- targets |> group_by(grupo) |> summarise(initiated = sum(quadro == 1), reached = sum(quadro == 3))
say("Reached the critical verb: ", sum(reach$reached), " of ", sum(reach$initiated), " (",
    pct(sum(reach$reached) / sum(reach$initiated)), "); by group ",
    paste0(reach$grupo, " ", pct(reach$reached / reach$initiated), collapse = ", "))

# Table 4: accuracy by group and item set, and fillers with an inflected distractor
fillers <- bind_rows(
  e2_frames |> filter(condicao == "distratorWrongPast", quadro == 4),   # past form vs bare verb after won't
  e2_frames |> filter(condicao == "distratorWrongTP",   quadro == 3))   # third-person form vs will
table4 <- bind_rows(
  e2 |> group_by(grupo, set) |> summarise(correct = sum(acerto), trials = n(), .groups = "drop"),
  fillers |> group_by(grupo) |> summarise(correct = sum(acerto), trials = n()) |> mutate(set = "Fillers")) |>
  mutate(accuracy = correct / trials)
write.csv(table4, "results/table4_exp2_accuracy.csv", row.names = FALSE)

# Table 5: model of the two distractor-favored sets --------------------------
# Group varies between participants, so the only possible random slope is a
# by-item slope for group. It is singular and does not improve the fit, so the
# final model has random intercepts only.
comp <- e2 |> filter(condicao != "control") |>
  mutate(g5 = as.numeric(grupo == "VLT-5"), g43 = as.numeric(grupo == "VLT-4+3"))
both <- comp |> group_by(grupo) |> summarise(correct = sum(acerto), trials = n())
say("Distractor-favored sets combined: ",
    paste0(both$grupo, " ", pct(both$correct / both$trials), " (", both$correct, " of ", both$trials, ")", collapse = "; "))

m2_max <- suppressMessages(glmer(acerto ~ grupo + (1 | arquivo) + (1 + grupo | frase),
                                 data = comp, family = binomial, control = ctl))
m2_zcp <- suppressMessages(glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase) + (0 + g5 | frase) + (0 + g43 | frase),
                                 data = comp, family = binomial, control = ctl))
m2 <- glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase),
            data = comp, family = binomial, control = ctl)               # final model
say("By-item slopes singular: ", isSingular(m2_max, tol = 1e-4), " / ", isSingular(m2_zcp, tol = 1e-4),
    "; vs intercepts only: ", lrt_text(m2, m2_zcp))

probs2 <- as.data.frame(emmeans(m2, ~ grupo, type = "response"))
say("Estimated probabilities: ", paste0(probs2$grupo, " ", sprintf("%.3f", probs2$prob), collapse = ", "))

# Pairwise contrasts: odds ratios with unadjusted 95% CIs and Holm-adjusted p values
emm2 <- emmeans(m2, ~ grupo)
ci2 <- as.data.frame(confint(pairs(emm2, type = "response"), adjust = "none"))
ph2 <- as.data.frame(pairs(emm2, adjust = "holm"))
contrasts2 <- data.frame(contrast = c("NS vs. VLT-5", "NS vs. VLT-4+3", "VLT-5 vs. VLT-4+3"),
                         odds_ratio = ci2$odds.ratio, lower = ci2$asymp.LCL, upper = ci2$asymp.UCL,
                         p_holm = ph2$p.value)
write.csv(contrasts2, "results/table5_exp2_contrasts.csv", row.names = FALSE)
say("Contrasts: ", paste0(contrasts2$contrast, " OR = ", sprintf("%.2f [%.2f, %.2f]", contrasts2$odds_ratio,
    contrasts2$lower, contrasts2$upper), ", Holm ", p3(contrasts2$p_holm), collapse = "; "))

tab_model(m2,
          dv.labels = "Distractor-favored sets",
          pred.labels = c("(Intercept), NS", "Group: VLT-5 vs. NS", "Group: VLT-4+3 vs. NS"),
          string.pred = "Predictor", string.est = "Odds ratio", string.ci = "95% CI",
          digits = 2, p.style = "numeric",
          title = "Table 5. Experiment 2: Logistic mixed-effects model of accuracy in the distractor-favored sets",
          file = "results/table5_exp2_model.html")

# Table 7 (Appendix 2): robustness checks -------------------------------------
per_person <- comp |> group_by(grupo, arquivo) |> summarise(acc = mean(acerto), .groups = "drop")
low_native <- per_person$arquivo[per_person$grupo == "NS" & per_person$acc < .5]
holm_p <- function(d, formula = acerto ~ grupo + (1 | arquivo) + (1 | frase)) {
  m <- suppressMessages(glmer(formula, data = d, family = binomial, control = ctl))
  as.data.frame(pairs(emmeans(m, ~ grupo), adjust = "holm"))$p.value
}
table7 <- rbind(
  "Primary analysis"                        = ph2$p.value,
  "Misspelled item retained"                = holm_p(filter(e2_all_items, condicao %in% c("firstCondition", "secondCondition"))),
  "Native file marked for exclusion removed" = holm_p(filter(comp, !pre_marked_exclusion %in% c("True", "TRUE", TRUE))),
  "Native reader below 50% removed"          = holm_p(filter(comp, !arquivo %in% low_native)),
  "Maximal model, by-item slope for group"   = as.data.frame(pairs(emmeans(m2_max, ~ grupo), adjust = "holm"))$p.value)
colnames(table7) <- contrasts2$contrast
write.csv(table7, "results/table7_exp2_robustness.csv")
say("Robustness (Holm p):"); capture.output(print(round(table7, 3)), file = key, append = TRUE)

# Manner vs temporal set and individual variation ------------------------------
say("By set: ", paste0(table4$grupo, " ", table4$set, " ", pct(table4$accuracy), collapse = "; "))
say("Lowest participant accuracy in the distractor-favored sets: ",
    paste0(levels(per_person$grupo), " ",
           pct(tapply(per_person$acc, per_person$grupo, min)), collapse = ", "))
# The two lowest scorers (NS and VLT-5): accuracy on the other items
lowest <- per_person |> group_by(grupo) |> slice_min(acc, n = 1, with_ties = FALSE) |> filter(acc < .5)
for (id in lowest$arquivo) {
  tf <- filter(e2, arquivo == id, condicao == "control"); fl <- filter(fillers, arquivo == id)
  say("  ", id, ": target-favored ", sum(tf$acerto), " of ", nrow(tf), ", fillers ", sum(fl$acerto), " of ", nrow(fl))
}

# Figure 2: per-participant accuracy in the distractor-favored sets
set.seed(1)
fig2 <- ggplot(per_person, aes(grupo, acc)) +
  geom_hline(yintercept = .5, linetype = "dotted", colour = "grey50") +
  geom_boxplot(width = .55, fill = "grey88", outlier.shape = NA) +
  geom_jitter(width = .12, height = 0, size = 1.6, alpha = .6, colour = "grey20") +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent_format(accuracy = 1)) +
  labs(x = "Group", y = "Participant-level conditional accuracy") +
  theme_classic(base_size = 12)
ggsave("figures/figure2_exp2_by_participant.png", fig2, width = 7, height = 4.4, dpi = 600)

# Data of the nine participants at VLT-2 and VLT-1 (not analyzed)
read.csv("csv/exp2_critical_frame.csv", stringsAsFactors = FALSE) |>
  filter(grupo %in% c("VLT-2", "VLT-1"), frase != "frase1", condicao %in% names(sets)) |>
  group_by(grupo, set = sets[condicao]) |>
  summarise(participants = n_distinct(arquivo), correct = sum(acerto), trials = n(), .groups = "drop") |>
  write.csv("results/exp2_vlt2_vlt1_descriptive.csv", row.names = FALSE)


# =============================================================================
# Model fit (ICC and R2 in Tables 2 and 5), summaries and software versions
# =============================================================================
fit <- function(m) sprintf("ICC = %.2f, marginal R2 = %.3f, conditional R2 = %.3f",
                           icc(m)$ICC_adjusted, r2_nakagawa(m)$R2_marginal, r2_nakagawa(m)$R2_conditional)
say("\nModel fit: Exp 1 final model ", fit(m1), "; Exp 2 final model ", fit(m2))

log_print("Exp 1 maximal model (singular), variance components", VarCorr(m1_max))
log_print("Exp 1 final model", summary(m1))
log_print("Exp 1 third-person items only", summary(m1_chance))
log_print("Exp 1 vocabulary model", summary(m1v))
log_print("Exp 1 vocabulary interaction test", anova(m1v0, m1v))
log_print("Exp 2 by-item slope model (singular), variance components", VarCorr(m2_max))
log_print("Exp 2 by-item slopes vs intercepts only", anova(m2, m2_zcp))
log_print("Exp 2 final model", summary(m2))
writeLines(capture.output(sessionInfo()), "results/session_info.txt")
message("Done. Check results/key_numbers.txt against the paper.")
