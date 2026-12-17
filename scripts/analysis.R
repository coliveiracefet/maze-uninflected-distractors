# Uninflected verb forms as distractors in the maze task
# Analysis script. Run it line by line (Cmd+Enter) to see each result in the console.
#
# Before running: set the working directory to the root of the repository
# (Session > Set Working Directory > Choose Directory).
# Packages: install.packages(c("dplyr", "ggplot2", "lme4", "emmeans", "performance", "sjPlot"))
# The reported analyses were run in RStudio 2026.11.1+204 with R 4.6.0.

library(dplyr)
library(ggplot2)
library(lme4)
library(emmeans)
library(performance)
library(sjPlot)

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# Optimizer used in every model
ctl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 4e5))


# =============================================================================
# EXPERIMENT 1
# =============================================================================

# Data --------------------------------------------------------------------------
# Only the 124 participants with a vocabulary (VLT) classification are analyzed.
vlt <- read.csv("csv/exp1_vlt_levels.csv")
vlt <- filter(vlt, !is.na(vlt_level))

frames1 <- read.csv("csv/exp1_all_frames.csv")      # one row per displayed segment
frames1 <- filter(frames1, participante %in% vlt$participante)
frames1$estrutura <- factor(frames1$estrutura, levels = c("noun phrase", "dative", "question", "third person"))

e1 <- read.csv("csv/exp1_critical_frame.csv")        # third segment only
e1 <- filter(e1, participante %in% vlt$participante)
e1 <- left_join(e1, vlt, by = "participante")
e1$item_type <- ifelse(e1$estrutura == "third person", 0.5, -0.5)   # -0.5 = comparison items, 0.5 = third-person items

n_distinct(e1$participante)                       # 124
table(vlt$vlt_level)                              # vocabulary levels

# Table 1 -----------------------------------------------------------------------
table1 <- frames1 |>
  group_by(estrutura) |>
  summarise(initiated = sum(quadro == 1), reached = sum(quadro == 3))
correct1 <- e1 |> group_by(estrutura) |> summarise(correct = sum(acerto))
table1 <- left_join(table1, correct1, by = "estrutura") |>
  mutate(reach = reached / initiated, accuracy = correct / reached)
table1
write.csv(table1, "results/table1_exp1_flow.csv", row.names = FALSE)

# Accuracy at the first segment (errors there did not end the sentence)
frames1 |> filter(quadro == 1) |> group_by(estrutura) |> summarise(accuracy = mean(acerto))

# Table 2: models of item type ----------------------------------------------------
# Maximal model: correlated by-participant slope (singular)
m1_max <- glmer(acerto ~ item_type + (1 + item_type | participante) + (1 | frase),
                data = e1, family = binomial, control = ctl)
isSingular(m1_max)

# Final model: uncorrelated by-participant slope
m1 <- glmer(acerto ~ item_type + (1 | participante) + (0 + item_type | participante) + (1 | frase),
            data = e1, family = binomial, control = ctl)
summary(m1)

# Random intercepts only
m1_int <- glmer(acerto ~ item_type + (1 | participante) + (1 | frase),
                data = e1, family = binomial, control = ctl)
anova(m1_int, m1)                                 # does the slope improve the fit?
exp(fixef(m1_int)["item_type"])                          # odds ratio with intercepts only

# Estimated probabilities of a correct choice
emmeans(m1, ~ item_type, at = list(item_type = c(-0.5, 0.5)), type = "response")

# Third-person items against chance (odds ratio 1 = probability .50)
m1_chance <- glmer(acerto ~ 1 + (1 | participante) + (1 | frase),
                   data = filter(e1, estrutura == "third person"),
                   family = binomial, control = ctl)
summary(m1_chance)

tab_model(m1, m1_chance,
          dv.labels = c("All items", "Third-person items only"),
          pred.labels = c("(Intercept)", "Item type (third person vs. comparison)"),
          string.pred = "Predictor", string.est = "Odds ratio", string.ci = "95% CI",
          p.style = "numeric", file = "results/table2_exp1_models.html")

# Table 3 and exploratory model: vocabulary group ------------------------------------
e1$item <- ifelse(e1$item_type > 0, "third person", "comparison")
table3 <- e1 |>
  group_by(vlt_group_descriptive, item) |>
  summarise(participants = n_distinct(participante), correct = sum(acerto),
            trials = n(), accuracy = mean(acerto), .groups = "drop")
table3
write.csv(table3, "results/table3_exp1_vocabulary.csv", row.names = FALSE)

# Two groups in the model: VLT-0 and VLT-1+
e1$grp <- factor(e1$vlt_group_model, levels = c("VLT-0", "VLT-1+"))
m1v <- glmer(acerto ~ item_type * grp + (1 | participante) + (0 + item_type | participante) + (1 | frase),
             data = e1, family = binomial, control = ctl)
m1v_no_int <- update(m1v, . ~ . - item_type:grp)
anova(m1v_no_int, m1v)                            # interaction test

# Third person vs comparison items within each group (Holm-adjusted)
pairs(emmeans(m1v, ~ item_type | grp, at = list(item_type = c(0.5, -0.5))), adjust = "holm")

# Third-person items against chance in each group
m1v_chance <- glmer(acerto ~ 0 + grp + (1 | participante) + (1 | frase),
                    data = filter(e1, item == "third person"),
                    family = binomial, control = ctl)
summary(m1v_chance)
plogis(fixef(m1v_chance))                         # estimated probabilities


# =============================================================================
# EXPERIMENT 2
# =============================================================================

# Data --------------------------------------------------------------------------
# Groups: NS, VLT-5 and VLT-4+3 (VLT-4 and VLT-3 combined).
# VLT-2 and VLT-1 (nine participants) are too few to form groups.
# The target item with a misspelled option (frase1) is excluded.
combine_groups <- function(d) {
  d <- filter(d, grupo %in% c("NS", "VLT-5", "VLT-4", "VLT-3"))
  d$grupo <- ifelse(d$grupo %in% c("VLT-4", "VLT-3"), "VLT-4+3", d$grupo)
  d$grupo <- factor(d$grupo, levels = c("NS", "VLT-5", "VLT-4+3"))
  d
}
frames2 <- read.csv("csv/exp2_all_frames.csv") |> filter(frase != "frase1") |> combine_groups()
e2_raw  <- read.csv("csv/exp2_critical_frame.csv")
e2_all  <- combine_groups(e2_raw)                 # includes frase1, for one robustness check
e2      <- filter(e2_all, frase != "frase1")
e2$set  <- factor(recode(e2$condicao, control = "Target-favored, temporal",
                         firstCondition = "Distractor-favored, temporal",
                         secondCondition = "Distractor-favored, manner"),
                  levels = c("Target-favored, temporal", "Distractor-favored, temporal",
                             "Distractor-favored, manner"))

table(distinct(e2, arquivo, grupo)$grupo)         # participants per group

# Target sentences that reached the critical verb
frames2 |> filter(alvo %in% c("True", "TRUE")) |>
  group_by(grupo) |> summarise(initiated = sum(quadro == 1), reached = sum(quadro == 3))

# Table 4 -----------------------------------------------------------------------
# Fillers in which an inflected form was the incorrect option
fillers <- bind_rows(filter(frames2, condicao == "distratorWrongPast", quadro == 4),
                     filter(frames2, condicao == "distratorWrongTP", quadro == 3))
table4 <- bind_rows(
  e2 |> group_by(grupo, set) |> summarise(correct = sum(acerto), trials = n(), .groups = "drop") |>
    mutate(set = as.character(set)),
  fillers |> group_by(grupo) |> summarise(correct = sum(acerto), trials = n()) |> mutate(set = "Fillers")) |>
  mutate(accuracy = correct / trials)
table4
write.csv(table4, "results/table4_exp2_accuracy.csv", row.names = FALSE)

# Table 5: model of the two distractor-favored sets ---------------------------------------
comp <- filter(e2, condicao != "control")
comp |> group_by(grupo) |> summarise(correct = sum(acerto), trials = n(), accuracy = mean(acerto))

# Maximal model: by-item slope for group (singular)
m2_max <- glmer(acerto ~ grupo + (1 | arquivo) + (1 + grupo | frase),
                data = comp, family = binomial, control = ctl)
isSingular(m2_max)

# Uncorrelated by-item slopes (singular)
comp$g5  <- as.numeric(comp$grupo == "VLT-5")
comp$g43 <- as.numeric(comp$grupo == "VLT-4+3")
m2_slopes <- glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase) + (0 + g5 | frase) + (0 + g43 | frase),
                   data = comp, family = binomial, control = ctl)
isSingular(m2_slopes)

# Final model: random intercepts only
m2 <- glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase),
            data = comp, family = binomial, control = ctl)
anova(m2, m2_slopes)                              # do the slopes improve the fit?
summary(m2)

emmeans(m2, ~ grupo, type = "response")           # estimated probabilities

# Pairwise contrasts: odds ratios with unadjusted 95% CIs, Holm-adjusted p values
contrasts2 <- confint(pairs(emmeans(m2, ~ grupo), type = "response"), adjust = "none")
contrasts2
pairs(emmeans(m2, ~ grupo), adjust = "holm")
write.csv(contrasts2, "results/table5_exp2_contrasts.csv", row.names = FALSE)

tab_model(m2,
          pred.labels = c("(Intercept), NS", "Group: VLT-5 vs. NS", "Group: VLT-4+3 vs. NS"),
          string.pred = "Predictor", string.est = "Odds ratio", string.ci = "95% CI",
          p.style = "numeric", file = "results/table5_exp2_model.html")

# Table 7 (Appendix 2): robustness checks, Holm-adjusted p values ---------------------
holm  <- function(m) summary(pairs(emmeans(m, ~ grupo), adjust = "holm"))$p.value
refit <- function(d) glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase),
                           data = d, family = binomial, control = ctl)

by_person <- comp |> group_by(grupo, arquivo) |> summarise(accuracy = mean(acerto), .groups = "drop")
low_native <- by_person$arquivo[by_person$grupo == "NS" & by_person$accuracy < .5]

table7 <- rbind(
  "Primary analysis"                         = holm(m2),
  "Misspelled item retained"                 = holm(refit(filter(e2_all, condicao %in% c("firstCondition", "secondCondition")))),
  "Native file marked for exclusion removed" = holm(refit(filter(comp, !pre_marked_exclusion %in% c("True", "TRUE")))),
  "Native reader below 50% removed"          = holm(refit(filter(comp, !arquivo %in% low_native))),
  "Maximal model, by-item slope for group"   = holm(m2_max))
colnames(table7) <- c("NS vs. VLT-5", "NS vs. VLT-4+3", "VLT-5 vs. VLT-4+3")
round(table7, 3)
write.csv(table7, "results/table7_exp2_robustness.csv")

# Individual variation and Figure 2 --------------------------------------------------
by_person |> group_by(grupo) |> summarise(min = min(accuracy), median = median(accuracy))

# The two lowest scorers (below 50%): correct answers on the target-favored items and the fillers
lowest <- by_person$arquivo[by_person$accuracy < .5]
e2 |> filter(arquivo %in% lowest, condicao == "control") |>
  group_by(arquivo) |> summarise(correct = sum(acerto), trials = n())
fillers |> filter(arquivo %in% lowest) |>
  group_by(arquivo) |> summarise(correct = sum(acerto), trials = n())

set.seed(1)
figure2 <- ggplot(by_person, aes(grupo, accuracy)) +
  geom_hline(yintercept = .5, linetype = "dotted", colour = "grey50") +
  geom_boxplot(width = .55, fill = "grey88", outlier.shape = NA) +
  geom_jitter(width = .12, height = 0, size = 1.6, alpha = .6, colour = "grey20") +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent_format(accuracy = 1)) +
  labs(x = "Group", y = "Participant-level conditional accuracy") +
  theme_classic(base_size = 12)
figure2
ggsave("figures/figure2_exp2_by_participant.png", figure2, width = 7, height = 4.4, dpi = 600)

# Descriptive data of the nine participants at VLT-2 and VLT-1 (not analyzed)
vlt21 <- e2_raw |>
  filter(grupo %in% c("VLT-2", "VLT-1"), frase != "frase1",
         condicao %in% c("control", "firstCondition", "secondCondition")) |>
  group_by(grupo, condicao) |>
  summarise(participants = n_distinct(arquivo), correct = sum(acerto), trials = n(), .groups = "drop")
vlt21
write.csv(vlt21, "results/exp2_vlt2_vlt1_descriptive.csv", row.names = FALSE)


# =============================================================================
# Model fit reported in Tables 2 and 5 (ICC and R2), and software versions
# =============================================================================
icc(m1); r2_nakagawa(m1)
icc(m2); r2_nakagawa(m2)

writeLines(capture.output(sessionInfo()), "results/session_info.txt")
