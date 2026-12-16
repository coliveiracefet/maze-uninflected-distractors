# Data and code: uninflected verb forms as distractors in the maze task

This repository contains the anonymized data and the R script that reproduce every table, figure and statistic in the paper "Uninflected verb forms as distractors in the maze task: Selection accuracy in L2 and native readers of English".

## How to reproduce

1. Install the packages once:
   ```r
   install.packages(c("dplyr", "ggplot2", "lme4", "emmeans", "performance", "sjPlot"))
   ```
2. In RStudio, open `scripts/analysis.R`, set the working directory to the root of this repository (Session > Set Working Directory > Choose Directory) and click Source. From a terminal, run `Rscript scripts/analysis.R` from the root.
3. Open `results/key_numbers.txt`. It lists every number reported in the text, in the order of the paper.

The reported analyses were run in RStudio 2026.11.1+204 with R 4.6.0, lme4 2.0-1, emmeans 2.0.3 and performance 0.16.0 (see `results/session_info.txt`). The script takes a few minutes.

## Contents

| Path | Content |
|---|---|
| `scripts/analysis.R` | The analysis script, organized in the order of the paper |
| `csv/` | Data used by the script (see Data files below) |
| `raw_exp1/` | Experiment 1. Spreadsheet compiled from the PsyToolkit logs, one row per displayed segment |
| `raw_exp2/` | Experiment 2. One PsyToolkit log per participant (NS-01 to NS-21, L2-01 to L2-48) |
| `materials_exp1/` | PsyToolkit files of Experiment 1: experiment script and all sentences and distractors |
| `participants_exp2.csv` | Experiment 2 participant codes, profile and original VLT level |
| `results/` | Outputs of the script |
| `figures/` | `figure1_maze_example.png` (Figure 1, an illustration) and `figure2_exp2_by_participant.png` (Figure 2, drawn by the script) |

## Outputs and where they appear in the paper

| File | Paper |
|---|---|
| `key_numbers.txt` | All numbers reported in the text |
| `table1_exp1_flow.csv` | Table 1 |
| `table2_exp1_models.html` | Table 2 (sjPlot `tab_model` format) |
| `table3_exp1_vocabulary.csv` | Table 3 |
| `table4_exp2_accuracy.csv` | Table 4 |
| `table5_exp2_model.html`, `table5_exp2_contrasts.csv` | Table 5 |
| `table7_exp2_robustness.csv` | Table 7 (Appendix 2) |
| `exp2_vlt2_vlt1_descriptive.csv` | Descriptive results of the nine participants at VLT-2 and VLT-1, not analyzed |
| `models.txt` | Model summaries and likelihood-ratio tests |
| `session_info.txt` | R and package versions |

## Participants included

- Experiment 1: 124 of the 143 students with maze records. The students took the Vocabulary Levels Test (VLT) in 2019, and the classification sheets identified them by name. The maze logs were anonymized later, so the two records were linked by name with a private key that is not part of this repository. The other 19 either had no VLT record or were recorded in the maze logs under a name that did not identify them unambiguously, and they are coded `NA` in `csv/exp1_vlt_levels.csv`.
- Experiment 2: 21 native readers (NS) and 39 L2 users in two vocabulary groups, VLT-5 (n = 19) and VLT-4+3 (13 at VLT-4 and 7 at VLT-3). The nine participants at VLT-2 (n = 6) and VLT-1 (n = 3) are too few to form groups. Their logs are in `raw_exp2/`.

## Models

Accuracy at the critical segment is analyzed with logistic mixed-effects models (lme4), with crossed random effects for participants and items. Each model starts with the most complex random-effects structure that the design allows and is simplified when the fit is singular. A random slope is kept only if a likelihood-ratio test shows that it improves the fit. Confidence intervals are not adjusted, and the p values of the Experiment 2 group contrasts are Holm-adjusted.

- Experiment 1: the final model has an uncorrelated by-participant slope for item type. The model with the correlated slope is singular.
- Experiment 2: the by-item slopes for group are singular and do not improve the fit, so the final model has random intercepts only. The robustness check with the maximal model uses this singular fit, so its p values may differ slightly between R and lme4 versions.

## Data files (`csv/`)

`exp1_all_frames.csv` and `exp2_all_frames.csv` have one row per displayed segment. `exp1_critical_frame.csv` and `exp2_critical_frame.csv` have the critical (third) segment only. `exp1_vlt_levels.csv` gives the VLT level of each Experiment 1 participant.

| Column | Meaning |
|---|---|
| `participante` (Exp. 1), `arquivo` (Exp. 2) | Participant code |
| `frase` | Sentence identifier |
| `estrutura` (Exp. 1) | Structure: third person, dative, question, noun phrase |
| `condicao` (Exp. 2) | Item set. `control` = target-favored, temporal. `firstCondition` = distractor-favored, temporal. `secondCondition` = distractor-favored, manner. `distratorWrongTP` and `distratorWrongPast` = fillers with an inflected form as the incorrect option. Other labels belong to two unrelated studies |
| `quadro` | Segment (frame) number, 1 to 4 |
| `acerto` | 1 = correct, 0 = error (including no response within 7,000 ms) |
| `rt` | Latency in ms (not analyzed) |
| `grupo` (Exp. 2) | NS or original VLT level (VLT-1 to VLT-5). The script combines VLT-4 and VLT-3 |
| `alvo` (Exp. 2) | Target sentence of this study |
| `pre_marked_exclusion` (Exp. 2) | Native file that the original research team had marked for exclusion. It is kept in the main analysis and removed in one robustness check |
| `vlt_level`, `vlt_group_descriptive`, `vlt_group_model` (Exp. 1) | VLT level (0 to 4 or NA), the groups of Table 3 and the two groups of the model (VLT-0 and VLT-1+) |

## Known irregularities

- Experiment 1: in the records of all 143 students, 28 of the 4,576 trials have a frame index that does not start at 1. They are kept.
- Experiment 2: one target item (`frase1`) had a misspelled inflected option (imitaded). It is excluded from the main analysis and kept in one robustness check.
