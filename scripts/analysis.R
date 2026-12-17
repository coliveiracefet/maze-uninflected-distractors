# Uninflected verb forms as distractors in the maze task
# Open maze-distractors.Rproj in RStudio and run this script line by line (Cmd+Enter).

# install.packages(c("dplyr", "ggplot2", "lme4", "emmeans", "performance", "sjPlot"))

library(dplyr)
library(ggplot2)
library(lme4)
library(emmeans)
library(performance)
library(sjPlot)


##### EXPERIMENT 1 #####

# Load data
vlt <- read.csv("csv/exp1_vlt_levels.csv")            # vocabulary level of each participant
all_segments1 <- read.csv("csv/exp1_all_frames.csv")  # every segment shown
exp1 <- read.csv("csv/exp1_critical_frame.csv")       # third segment only (the critical one)

# Keep only the 124 participants with a vocabulary level
vlt <- vlt %>% filter(!is.na(vlt_level))
all_segments1 <- all_segments1 %>% filter(participante %in% vlt$participante)
exp1 <- exp1 %>% filter(participante %in% vlt$participante)
exp1 <- left_join(exp1, vlt, by = "participante")
table(vlt$vlt_level)

# Item type: -0.5 = comparison items, 0.5 = third-person items
exp1$item_type <- ifelse(exp1$estrutura == "third person", 0.5, -0.5)


## Table 1 ##
# Sentences that began and that reached the third segment
all_segments1 %>%
  group_by(estrutura) %>%
  summarise(began = sum(quadro == 1), reached = sum(quadro == 3))

# Accuracy at the third segment
exp1 %>%
  group_by(estrutura) %>%
  summarise(correct = sum(acerto), accuracy = mean(acerto))

# Accuracy at the first segment
all_segments1 %>%
  filter(quadro == 1) %>%
  group_by(estrutura) %>%
  summarise(accuracy = mean(acerto))


## Table 2 ##
# Full model (random slope for item type by participant) -> singular
model1_full <- glmer(acerto ~ item_type + (1 + item_type | participante) + (1 | frase),
                     data = exp1, family = binomial,
                     control = glmerControl(optimizer = "bobyqa"))
isSingular(model1_full)

# Same model without the correlation between intercept and slope (|| instead of |)
model1 <- glmer(acerto ~ item_type + (1 + item_type || participante) + (1 | frase),
                data = exp1, family = binomial,
                control = glmerControl(optimizer = "bobyqa"))

# Model with random intercepts only
model1_reduced <- glmer(acerto ~ item_type + (1 | participante) + (1 | frase),
                        data = exp1, family = binomial,
                        control = glmerControl(optimizer = "bobyqa"))

# Does the random slope improve the model? (yes, so model1 is the final model)
anova(model1_reduced, model1)

summary(model1)
summary(model1_reduced)   # same result with random intercepts only

# Estimated probability of a correct choice for each item type
emmeans(model1, ~ item_type, at = list(item_type = c(-0.5, 0.5)), type = "response")

# Third-person items only: is accuracy above chance? (odds ratio 1 = 50%)
exp1_third <- exp1 %>% filter(estrutura == "third person")
model1_chance <- glmer(acerto ~ 1 + (1 | participante) + (1 | frase),
                       data = exp1_third, family = binomial,
                       control = glmerControl(optimizer = "bobyqa"))
summary(model1_chance)

tab_model(model1, model1_chance)
icc(model1)
r2_nakagawa(model1)


## Table 3 ##
# Accuracy by vocabulary group and item type
exp1 %>%
  group_by(vlt_group_descriptive, estrutura == "third person") %>%
  summarise(participants = n_distinct(participante), correct = sum(acerto),
            trials = n(), accuracy = mean(acerto))

# Model with vocabulary group (VLT-0 vs VLT-1+) and its interaction with item type
model1_vlt <- glmer(acerto ~ item_type * vlt_group_model + (1 + item_type || participante) + (1 | frase),
                    data = exp1, family = binomial,
                    control = glmerControl(optimizer = "bobyqa"))
model1_vlt_reduced <- glmer(acerto ~ item_type + vlt_group_model + (1 + item_type || participante) + (1 | frase),
                            data = exp1, family = binomial,
                            control = glmerControl(optimizer = "bobyqa"))

# Does the interaction improve the model?
anova(model1_vlt_reduced, model1_vlt)

# Post-hoc: third person vs comparison items within each vocabulary group
post.hoc1 <- emmeans(model1_vlt, ~ item_type | vlt_group_model, at = list(item_type = c(0.5, -0.5)))
pairs(post.hoc1, adjust = "holm")

# Third-person items against chance in each vocabulary group
# (0 + vlt_group_model gives one estimate per group)
model1_vlt_chance <- glmer(acerto ~ 0 + vlt_group_model + (1 | participante) + (1 | frase),
                           data = exp1_third, family = binomial,
                           control = glmerControl(optimizer = "bobyqa"))
summary(model1_vlt_chance)
plogis(fixef(model1_vlt_chance))   # estimates as probabilities


##### EXPERIMENT 2 #####

# Load data
all_segments2 <- read.csv("csv/exp2_all_frames.csv")
exp2 <- read.csv("csv/exp2_critical_frame.csv")

# Groups: native readers (NS), VLT-5 and VLT-4+3 (VLT-4 and VLT-3 together)
all_segments2 <- all_segments2 %>% filter(grupo %in% c("NS", "VLT-5", "VLT-4", "VLT-3"))
exp2 <- exp2 %>% filter(grupo %in% c("NS", "VLT-5", "VLT-4", "VLT-3"))
all_segments2$grupo[all_segments2$grupo %in% c("VLT-4", "VLT-3")] <- "VLT-4+3"
exp2$grupo[exp2$grupo %in% c("VLT-4", "VLT-3")] <- "VLT-4+3"
all_segments2$grupo <- factor(all_segments2$grupo, levels = c("NS", "VLT-5", "VLT-4+3"))
exp2$grupo <- factor(exp2$grupo, levels = c("NS", "VLT-5", "VLT-4+3"))

# Remove item frase1 (misspelled option)
exp2_with_frase1 <- exp2
exp2 <- exp2 %>% filter(frase != "frase1")
all_segments2 <- all_segments2 %>% filter(frase != "frase1")

# Participants per group
table(distinct(exp2, participante, grupo)$grupo)

# Target sentences that reached the critical verb
all_segments2 %>%
  filter(alvo == "True") %>%
  group_by(grupo) %>%
  summarise(began = sum(quadro == 1), reached = sum(quadro == 3))


## Table 4 ##
# control = target-favored; firstCondition = distractor-favored, temporal;
# secondCondition = distractor-favored, manner
exp2 %>%
  group_by(grupo, condicao) %>%
  summarise(correct = sum(acerto), trials = n(), accuracy = mean(acerto))

# Fillers in which an inflected form was the wrong option
fillers <- all_segments2 %>%
  filter((condicao == "distratorWrongPast" & quadro == 4) | (condicao == "distratorWrongTP" & quadro == 3))
fillers %>%
  group_by(grupo) %>%
  summarise(correct = sum(acerto), trials = n(), accuracy = mean(acerto))


## Table 5 ##
# Only the two sets in which association favored the distractor
exp2_test <- exp2 %>% filter(condicao != "control")
exp2_test %>%
  group_by(grupo) %>%
  summarise(correct = sum(acerto), trials = n(), accuracy = mean(acerto))

# Full model (random slope for group by item) -> singular
model2_full <- glmer(acerto ~ grupo + (1 | participante) + (1 + grupo | frase),
                     data = exp2_test, family = binomial,
                     control = glmerControl(optimizer = "bobyqa"))
isSingular(model2_full)

# Same slopes without correlations -> also singular
# (vlt5 and vlt43 are 1 for that group and 0 for the others)
exp2_test$vlt5 <- ifelse(exp2_test$grupo == "VLT-5", 1, 0)
exp2_test$vlt43 <- ifelse(exp2_test$grupo == "VLT-4+3", 1, 0)
model2_slopes <- glmer(acerto ~ grupo + (1 | participante) + (1 + vlt5 + vlt43 || frase),
                       data = exp2_test, family = binomial,
                       control = glmerControl(optimizer = "bobyqa"))
isSingular(model2_slopes)

# Model with random intercepts only (final model)
model2 <- glmer(acerto ~ grupo + (1 | participante) + (1 | frase),
                data = exp2_test, family = binomial,
                control = glmerControl(optimizer = "bobyqa"))

# Do the slopes improve the model? (no, so model2 is the final model)
anova(model2, model2_slopes)

summary(model2)
tab_model(model2)
icc(model2)
r2_nakagawa(model2)

# Estimated probability of a correct choice in each group
emmeans(model2, ~ grupo, type = "response")

# Post-hoc: comparisons between groups
post.hoc2 <- emmeans(model2, ~ grupo)
confint(pairs(post.hoc2, type = "response"), adjust = "none")   # odds ratios and 95% CI
pairs(post.hoc2, adjust = "holm")                              # Holm-adjusted p values


## Table 7 (Appendix 2): the same model with other decisions ##
# 1. Keeping item frase1
data_check1 <- exp2_with_frase1 %>% filter(condicao != "control")
check1 <- glmer(acerto ~ grupo + (1 | participante) + (1 | frase), data = data_check1, family = binomial,
                control = glmerControl(optimizer = "bobyqa"))
pairs(emmeans(check1, ~ grupo), adjust = "holm")

# 2. Removing the native file that the original team had marked for exclusion
data_check2 <- exp2_test %>% filter(pre_marked_exclusion != "True")
check2 <- glmer(acerto ~ grupo + (1 | participante) + (1 | frase), data = data_check2, family = binomial,
                control = glmerControl(optimizer = "bobyqa"))
pairs(emmeans(check2, ~ grupo), adjust = "holm")

# 3. Removing the native reader with accuracy below 50% (NS-09)
data_check3 <- exp2_test %>% filter(participante != "NS-09")
check3 <- glmer(acerto ~ grupo + (1 | participante) + (1 | frase), data = data_check3, family = binomial,
                control = glmerControl(optimizer = "bobyqa"))
pairs(emmeans(check3, ~ grupo), adjust = "holm")

# 4. Full model (with the by-item slope)
pairs(emmeans(model2_full, ~ grupo), adjust = "holm")


## Individual variation and Figure 2 ##
# Accuracy of each participant
participants2 <- exp2_test %>%
  group_by(grupo, participante) %>%
  summarise(accuracy = mean(acerto))
participants2 %>%
  group_by(grupo) %>%
  summarise(lowest = min(accuracy), median = median(accuracy))

# The two participants below 50% (NS-09 and L2-30): target-favored items and fillers
exp2 %>%
  filter(participante %in% c("NS-09", "L2-30"), condicao == "control") %>%
  group_by(participante) %>%
  summarise(correct = sum(acerto), trials = n())
fillers %>%
  filter(participante %in% c("NS-09", "L2-30")) %>%
  group_by(participante) %>%
  summarise(correct = sum(acerto), trials = n())

# Figure 2
ggplot(participants2, aes(x = grupo, y = accuracy)) +
  geom_hline(yintercept = 0.5, linetype = "dotted") +
  geom_boxplot(fill = "grey88", outlier.shape = NA) +
  geom_jitter(width = 0.12, height = 0, alpha = 0.6) +
  labs(x = "Group", y = "Participant-level conditional accuracy") +
  theme_classic()
