# Data and code: uninflected verb forms as distractors in the maze task

This folder holds everything needed to reproduce the results reported in the manuscript "Uninflected verb forms as distractors in the maze task: Selection accuracy in L2 and native readers of English". It contains the anonymized raw data, the derived data files, one R script, its outputs and the figures.

In this version, Experiment 2 is analyzed with three groups: native readers (NS, n = 21), VLT-5 (n = 19) and VLT-4+3 (n = 20, combining 13 participants at VLT-4 and 7 at VLT-3). The 9 participants classified at VLT-2 (n = 6) and VLT-1 (n = 3) are not included in the analyses, because groups of this size do not allow reliable estimates. Their raw files are kept in `raw_exp2/` and their descriptive results are in `results/exp2_excluded_groups_descriptive.csv`. Experiment 1 is analyzed as in the earlier versions.

## Contents

| Path | Content |
|---|---|
| `raw_exp1/Maze_Inicial_Exp1_anon.xlsx` | Experiment 1. Spreadsheet compiled from the PsyToolkit logs, one row per displayed segment |
| `raw_exp2/*.txt` | Experiment 2. One PsyToolkit log per participant (NS-01 to NS-21, L2-01 to L2-48), all five VLT levels |
| `participants_exp2.csv` | Experiment 2 participant codes, profile, original VLT level and the flag for the pre-marked native file |
| `csv/` | Derived data. `exp1_all_frames.csv` and `exp2_all_frames.csv` have one row per displayed segment. `exp1_critical_frame.csv` and `exp2_critical_frame.csv` have the critical (third) segment only |
| `scripts/analysis_DELTA.R` | The only script needed. It runs every analysis and draws Figures 2, 3 and 4 |
| `results/` | Outputs of the script (see the list below) |
| `figures/` | The four figures of the manuscript. Figures 2 to 4 are drawn by the script at 600 dpi. Figure 1 is an illustration, not produced from data |
| `materials_exp1/` | PsyToolkit files of Experiment 1: `code.psy` (experiment script) and `phraseTables_exp1.txt` (all sentences and distractors) |

## How to reproduce

From the root of this folder:

```
Rscript scripts/analysis_DELTA.R
```

The script needs the R packages dplyr, tidyr, ggplot2, scales, lme4 and emmeans. The files in `results/` and `figures/` were produced with R 4.6.0, lme4 2.0-1 and emmeans 2.0.3 (see `results/session_info.txt`). The analysis was also run with R 4.5.3, lme4 2.0-6 and emmeans 2.0.5, with the same results to three decimal places. The bootstrap intervals use a fixed seed (20260913), and the horizontal jitter of the points in Figure 4 another (1).

If the folder path contains accented characters and R runs without a UTF-8 locale (for example on macOS from the Terminal), the figures may not be saved ("agg could not write to the given file"). In that case run:

```
LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8 Rscript scripts/analysis_DELTA.R
```

## Results files and where they appear in the manuscript

| File | Content | Manuscript |
|---|---|---|
| `exp1_flow.csv` | Sentences initiated, reaching the third segment, correct, conditional accuracy | Table 1 |
| `exp1_model_estimates.csv`, `exp1_odds_ratio.csv` | Model estimates and odds ratio, third-person items vs comparison items | Experiment 1, Results |
| `exp1_chance_model.csv` | Model fitted to the third-person items alone (comparison with .50) | Experiment 1, Results |
| `exp1_robustness_slope.csv` | Model with an uncorrelated by-participant random slope | Experiment 1, Results |
| `exp1_accuracy_by_segment.csv` | Accuracy by segment and structure | Figure 2 |
| `exp2_participants_by_group.csv` | Participants per group, with their original VLT level | Experiment 2, Participants |
| `exp2_condition_flow.csv` | Sentences initiated, reaching the critical verb, correct, by group and item set | Table 2 |
| `exp2_reach.csv` | Proportion of target sentences that reached the critical verb | Experiment 2, Results |
| `exp2_model_estimates.csv` | Estimated probabilities for the three groups | Experiment 2, Results |
| `exp2_group_contrasts_holm.csv`, `exp2_group_contrasts_odds_ratios.csv` | Pairwise contrasts, Holm-adjusted, and odds ratios | Experiment 2, Results |
| `exp2_robustness.csv` | Primary model and robustness checks (see below) | Experiment 2, Results |
| `exp2_filler_inflected_distractor.csv` | Accuracy in the 16 filler sentences in which an inflected form was the incorrect option | Experiment 2, Results |
| `exp2_participant_accuracy_distractor_favored.csv`, `exp2_individual_variation.csv` | Accuracy of each participant in the distractor-favored sets | Experiment 2, Results, and Figure 4 |
| `exp2_participant_bootstrap.csv` | Participant means and bootstrap intervals | Figure 3 |
| `exp2_excluded_groups_descriptive.csv` | Descriptive results for VLT-2 and VLT-1, not analyzed | Not reported |
| `model_diagnostics.csv`, `model_summaries.txt`, `session_info.txt` | Convergence, full model summaries, software versions | |

## Robustness checks for Experiment 2 (`exp2_robustness.csv`)

The contrast between native readers and VLT-4+3 (Holm-adjusted p = .021 in the primary model) was significant in every check:

- misspelled item retained: p = .030
- native file pre-marked for exclusion removed: p = .018
- native reader with 29% accuracy in the distractor-favored sets removed: p = .001 (with this reader removed, the contrast between native readers and VLT-5 also becomes significant, p = .028)
- by-item random slope for group: p = .044 (this model is singular)

The contrast between the two L2 groups was not significant in any check.

## Variables

Outcome codes (`status`): 1 = correct, 2 = error, 3 = no response within 7,000 ms. Codes 2 and 3 are scored as errors (`acerto` = 0).

| Column | Meaning |
|---|---|
| `participante` (Exp. 1), `arquivo` (Exp. 2) | Participant code |
| `frase` | Sentence identifier |
| `estrutura` (Exp. 1) | Sentence structure: third person, dative, question, noun phrase |
| `condicao` (Exp. 2) | Item set. `control` = target-favored, temporal. `firstCondition` = distractor-favored, temporal. `secondCondition` = distractor-favored, manner. `distratorWrongTP` and `distratorWrongPast` = sentences in which an inflected form was the incorrect option. The other labels are sentences from two unrelated studies |
| `quadro` | Frame index as recorded (1 to 4) |
| `posicao` (Exp. 1) | Position of the row within the trial |
| `ensaio` (Exp. 1) | Trial identifier |
| `opcoes` (Exp. 2) | The two options displayed |
| `tecla_correta` (Exp. 2) | Side of the correct option (1 = left, 2 = right) |
| `rt` | Latency in ms (not analyzed) |
| `acerto` | 1 = correct, 0 = error |
| `critico` | 1 = critical segment of a target sentence |
| `alvo` (Exp. 2) | Target sentence of this study |
| `perfil`, `grupo` (Exp. 2) | Native reader or L2 user, and original VLT level (NS, VLT-1 to VLT-5). The script combines VLT-4 and VLT-3 into VLT-4+3 |
| `faixa_frequencia` (Exp. 2) | True for the VLT frequency-band levels (1, 2, 3 and 5). Used in an earlier version of the analysis, not in this one |
| `pre_marked_exclusion` (Exp. 2) | Native file whose original name carried a note that the research team intended to exclude it. It is retained in the primary analysis |
| `bloco`, `linha_arquivo` (Exp. 2) | Block code and line number in the original log |

## Known irregularities in the records

- Experiment 1: in 28 of the 4,576 trials the frame index does not start at 1. They are kept, and the analysis uses the frame index as recorded.
- Experiment 1: 7 responses at the critical segment exceeded the display limit and were scored as errors. In Experiment 2 there were 2.
- Experiment 2: one target item (`frase1`) had a misspelled inflected option (imitaded instead of imitated). It is excluded from the primary analysis and retained in a robustness check.
- Experiment 2: one response in a sentence from an unrelated study was recorded with a negative latency (-854 ms). It does not involve a target item, and latencies are not analyzed.
