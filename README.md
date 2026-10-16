# Data and code for: When AI Offers Scaffolding or Answers: Goal Framing Shapes First Graders' Hypothetical Choice of AI Support but Does Not Reliably Shift Their Actual Choice

*Repository anonymized for peer review. Author names, institution, and the ethics approval number are given in the manuscript title page and will be added here after review.*

## Overview

First-grade children (N = 212) made hypothetical choices between a scaffolding AI and an answer-provision AI under a mastery-oriented and a performance-evaluative scenario. One week later, the same children were randomly assigned to one goal framing and made actual choices of either AI on each of 15 Raven's Standard Progressive Matrices items, after which they rated the systems they had used. This repository contains the de-identified data and the R code that reproduce every statistic reported in the manuscript and Supplementary Material.

## Files

| File | Content |
|------|---------|
| `data/phase2_children.csv` | One row per Phase 2 child (N = 212): sex, baseline measures, both Phase 1 hypothetical choices, framing condition, post-task ratings |
| `data/phase2_trials.csv` | One row per recorded AI selection (3,169 trials), with item identifier, set, position, and number of response alternatives |
| `code/01_analysis.R` | Reproduces all reported analyses; writes `results/results.txt` |
| `codebook.md` | Variable definitions and coding |

Fourteen children assessed in Phase 1 were absent from Phase 2; their Phase 1 data were not retained, and all analyses use the 212 children who completed both phases.

`code/00_prepare_data.R` documents how the de-identified files were derived from the authors' master file; the master file itself is not shared because it contains children's names.

## Reproducing the results

Requirements: R (≥ 4.3) with the package `geepack`.

```
Rscript code/01_analysis.R
```

| Section of `results/results.txt` | Manuscript location |
|---|---|
| Methods: Participants | Participants |
| Preliminary analyses and Table 2 | Preliminary Analyses; Table 2 |
| RQ1 | Hypothetical Choice Under Described Goal Framings |
| RQ2 | Randomized Goal Framing and Actual Choice Over the Course of the Task; Table 3 |
| RQ3 | Correspondence Between Hypothetical Choice and Actual Choice; Table 4 |
| Exploratory: Framing × Response Context | Exploratory analyses; Figure 2 (Wilson intervals) |
| RQ4 | Children's Evaluations of the Two AI Systems; Table S5 |
| SI S5, S6.1, S6.2 | Tables S2–S4 |

The bootstrap for the between-condition difference in κ uses a fixed seed; other results are deterministic.

## Ethics and de-identification

The study was approved by the university ethics committee (approval number withheld for review). Parents gave written informed consent and children gave verbal assent. Names and student numbers have been removed; child identifiers are randomly generated codes.

## License

Data and code are released under CC BY 4.0. Please cite the article if you use them.
