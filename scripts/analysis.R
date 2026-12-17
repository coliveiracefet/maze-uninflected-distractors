# Uninflected verb forms as distractors in the maze task
# Open maze-distractors.Rproj in RStudio and run this script line by line (Cmd+Enter).
# Packages: install.packages(c("dplyr", "ggplot2", "lme4", "emmeans", "performance", "sjPlot"))

library(dplyr)
library(ggplot2)
library(lme4)
library(emmeans)
library(performance)
library(sjPlot)

ctl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 4e5))


# EXPERIMENT 1 =================================================================

# Participants with a VLT classification (124 of 143)
vlt <- read.csv("csv/exp1_vlt_levels.csv") |> filter(!is.na(vlt_level))
table(vlt$vlt_level)

# All segments (for Table 1) and the third segment (for the models)
frames1 <- read.csv("csv/exp1_all_frames.csv") |> filter(participante %in% vlt$participante)
e1 <- read.csv("csv/exp1_critical_frame.csv") |>
  filter(participante %in% vlt$participante) |>
  left_join(vlt, by = "participante") |>
  mutate(item_type = ifelse(estrutura == "third person", 0.5, -0.5))   # -0.5 comparison, 0.5 third person

# Table 1: sentences that reached the third segment, and accuracy there
frames1 |> group_by(estrutura) |> summarise(initiated = sum(quadro == 1), reached = sum(quadro == 3))
e1 |> group_by(estrutura) |> summarise(correct = sum(acerto), accuracy = mean(acerto))

# Accuracy at the first segment
frames1 |> filter(quadro == 1) |> group_by(estrutura) |> summarise(accuracy = mean(acerto))

# Table 2: random effects (the maximal model is singular; the slope improves the fit)
m1_max <- glmer(acerto ~ item_type + (1 + item_type | participante) + (1 | frase),
                data = e1, family = binomial, control = ctl)
m1     <- glmer(acerto ~ item_type + (1 | participante) + (0 + item_type | participante) + (1 | frase),
                data = e1, family = binomial, control = ctl)
m1_int <- glmer(acerto ~ item_type + (1 | participante) + (1 | frase),
                data = e1, family = binomial, control = ctl)
isSingular(m1_max)
anova(m1_int, m1)

# Table 2: final model, estimated probabilities, and the model with intercepts only
summary(m1)
emmeans(m1, ~ item_type, at = list(item_type = c(-0.5, 0.5)), type = "response")
exp(fixef(m1_int))

# Table 2: third-person items against chance (odds ratio 1 = .50)
m1_chance <- glmer(acerto ~ 1 + (1 | participante) + (1 | frase),
                   data = filter(e1, estrutura == "third person"), family = binomial, control = ctl)
tab_model(m1, m1_chance, dv.labels = c("All items", "Third-person items only"))

# Table 3: accuracy by vocabulary group
e1 |> group_by(vlt_group_descriptive, third_person = item_type > 0) |>
  summarise(n = n_distinct(participante), correct = sum(acerto), trials = n(), accuracy = mean(acerto))

# Vocabulary model: VLT-0 vs VLT-1+
m1v <- glmer(acerto ~ item_type * vlt_group_model + (1 | participante) + (0 + item_type | participante) + (1 | frase),
             data = e1, family = binomial, control = ctl)
anova(update(m1v, . ~ . - item_type:vlt_group_model), m1v)
pairs(emmeans(m1v, ~ item_type | vlt_group_model, at = list(item_type = c(0.5, -0.5))), adjust = "holm")

# Third-person items against chance in each vocabulary group
m1v_chance <- glmer(acerto ~ 0 + vlt_group_model + (1 | participante) + (1 | frase),
                    data = filter(e1, estrutura == "third person"), family = binomial, control = ctl)
summary(m1v_chance)
plogis(fixef(m1v_chance))


# EXPERIMENT 2 =================================================================

# Groups NS, VLT-5 and VLT-4+3; item frase1 (misspelled option) excluded
frames2 <- read.csv("csv/exp2_all_frames.csv") |>
  filter(grupo %in% c("NS", "VLT-5", "VLT-4", "VLT-3"), frase != "frase1") |>
  mutate(grupo = factor(ifelse(grupo %in% c("VLT-4", "VLT-3"), "VLT-4+3", grupo),
                        levels = c("NS", "VLT-5", "VLT-4+3")))
e2 <- read.csv("csv/exp2_critical_frame.csv") |>
  filter(grupo %in% c("NS", "VLT-5", "VLT-4", "VLT-3")) |>
  mutate(grupo = factor(ifelse(grupo %in% c("VLT-4", "VLT-3"), "VLT-4+3", grupo),
                        levels = c("NS", "VLT-5", "VLT-4+3")))
e2_with_frase1 <- e2
e2 <- filter(e2, frase != "frase1")
table(distinct(e2, arquivo, grupo)$grupo)

# Target sentences that reached the critical verb
frames2 |> filter(alvo == "True") |> group_by(grupo) |> summarise(initiated = sum(quadro == 1), reached = sum(quadro == 3))

# Table 4: accuracy by group and item set
# control = target-favored; firstCondition = distractor-favored, temporal; secondCondition = distractor-favored, manner
e2 |> group_by(grupo, condicao) |> summarise(correct = sum(acerto), trials = n(), accuracy = mean(acerto))

# Table 4: fillers with an inflected form as the incorrect option
fillers <- bind_rows(filter(frames2, condicao == "distratorWrongPast", quadro == 4),
                     filter(frames2, condicao == "distratorWrongTP", quadro == 3))
fillers |> group_by(grupo) |> summarise(correct = sum(acerto), trials = n(), accuracy = mean(acerto))

# Table 5: the two distractor-favored sets
comp <- filter(e2, condicao != "control") |>
  mutate(vlt5 = as.numeric(grupo == "VLT-5"), vlt43 = as.numeric(grupo == "VLT-4+3"))   # used for the by-item slopes
comp |> group_by(grupo) |> summarise(correct = sum(acerto), trials = n(), accuracy = mean(acerto))

# Table 5: random effects (by-item slopes for group are singular and do not improve the fit)
m2_max <- glmer(acerto ~ grupo + (1 | arquivo) + (1 + grupo | frase),
                data = comp, family = binomial, control = ctl)
m2_slopes <- glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase) + (0 + vlt5 | frase) + (0 + vlt43 | frase),
                   data = comp, family = binomial, control = ctl)
m2 <- glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase),
            data = comp, family = binomial, control = ctl)
isSingular(m2_max); isSingular(m2_slopes)
anova(m2, m2_slopes)

# Table 5: final model, estimated probabilities and pairwise contrasts
summary(m2)
emmeans(m2, ~ grupo, type = "response")
confint(pairs(emmeans(m2, ~ grupo), type = "response"), adjust = "none")   # odds ratios, unadjusted 95% CI
pairs(emmeans(m2, ~ grupo), adjust = "holm")                              # Holm-adjusted p values
tab_model(m2)

# Table 7 (Appendix 2): robustness checks, Holm-adjusted p values
by_person <- comp |> group_by(grupo, arquivo) |> summarise(accuracy = mean(acerto), .groups = "drop")
low_native <- by_person$arquivo[by_person$grupo == "NS" & by_person$accuracy < .5]
holm <- function(data) {
  m <- glmer(acerto ~ grupo + (1 | arquivo) + (1 | frase), data = data, family = binomial, control = ctl)
  pairs(emmeans(m, ~ grupo), adjust = "holm")
}
holm(filter(e2_with_frase1, condicao != "control"))     # misspelled item retained
holm(filter(comp, pre_marked_exclusion != "True"))              # native file marked for exclusion removed
holm(filter(comp, arquivo != low_native))                # native reader below 50% removed
pairs(emmeans(m2_max, ~ grupo), adjust = "holm")         # maximal model

# Individual variation
by_person |> group_by(grupo) |> summarise(min = min(accuracy), median = median(accuracy))
lowest <- by_person$arquivo[by_person$accuracy < .5]
e2 |> filter(arquivo %in% lowest, condicao == "control") |> group_by(arquivo) |> summarise(correct = sum(acerto), trials = n())
fillers |> filter(arquivo %in% lowest) |> group_by(arquivo) |> summarise(correct = sum(acerto), trials = n())

# Figure 2
set.seed(1)
ggplot(by_person, aes(grupo, accuracy)) +
  geom_hline(yintercept = .5, linetype = "dotted", colour = "grey50") +
  geom_boxplot(width = .55, fill = "grey88", outlier.shape = NA) +
  geom_jitter(width = .12, height = 0, size = 1.6, alpha = .6) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(x = "Group", y = "Participant-level conditional accuracy") +
  theme_classic(base_size = 12)


# MODEL FIT (ICC and R2 in Tables 2 and 5) =====================================
icc(m1); r2_nakagawa(m1)
icc(m2); r2_nakagawa(m2)
