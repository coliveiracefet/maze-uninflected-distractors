# Uninflected verb forms as distractors in the maze task: data and R script

Anonymized data and the R script for every table and statistic in the paper.

## How to run

1. Install the packages: `install.packages(c("dplyr", "ggplot2", "lme4", "emmeans", "performance", "sjPlot"))`
2. Open `maze-distractors.Rproj` in RStudio, then open `scripts/analysis.R` and run it line by line. The comments name the table each step belongs to.

Analyses were run in RStudio 2026.11.1+204 with R 4.6.0, lme4 2.0-1, emmeans 2.0.3, performance 0.16.0 and sjPlot 2.9.0.

## Files

- `csv/`: data used by the script. `*_all_frames.csv` has one row per displayed segment and `*_critical_frame.csv` the critical (third) segment only. `exp1_vlt_levels.csv` gives the VLT level of each Experiment 1 participant (`NA` for the 19 who could not be matched to a VLT record).
- `raw_exp1/`, `raw_exp2/`: the original PsyToolkit records (Experiment 2: one log per participant).
- `materials_exp1/`: PsyToolkit script and sentence tables of Experiment 1 (`thirdPerson1` to `thirdPerson8` are the analyzed items, with the correct option in column 1 and the distractor in column 2).

## Main columns

| Column | Meaning |
|---|---|
| `participante` | Participant code |
| `frase` | Item |
| `quadro` | Segment, 1 to 4 |
| `acerto` | 1 = correct, 0 = error or no response within 7,000 ms |
| `estrutura` (Exp. 1) | third person, dative, question, noun phrase |
| `vlt_group_model` (Exp. 1) | Vocabulary group in the model: VLT-0 or VLT-1+ |
| `grupo` (Exp. 2) | NS or VLT level (VLT-4 and VLT-3 are combined in the script) |
| `condicao` (Exp. 2) | `control`: target-favored. `firstCondition`: distractor-favored, temporal. `secondCondition`: distractor-favored, manner. `distratorWrongTP` and `distratorWrongPast`: fillers. Other labels belong to unrelated studies |
| `alvo` (Exp. 2) | Target sentence of this study |
| `pre_marked_exclusion` (Exp. 2) | Native file marked for exclusion by the original team (removed only in one robustness check) |

Item `frase1` of Experiment 2 had a misspelled option and is excluded from the main analysis.
