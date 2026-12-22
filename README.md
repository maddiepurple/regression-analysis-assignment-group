# Statistical Analysis Assignment: Linear and Logistic Regression with Interaction

Group submission for GDT500 Analisa Pelbagai Variabel (Multivariable Analysis), Prof Kim.

**Published report (Posit Connect Cloud):** <https://01a29caa-0fe7-0161-9c43-e74e11f176df.share.connect.posit.cloud/>

**GitHub repository:** <https://github.com/maddiepurple/regression-analysis-assignment-group>

| Name | Matric number | Part |
|---|---|---|
| Dr. Aidil Hasibuan bin Abd Rahman | 24203204 | Review |
| Dr. Amalina binti Anuar | 24203205 | Review |
| Dr. Yazreen Najihah binti Mohd Nor | 24203206 | Logistic regression |
| Dr. Madiihah binti Mohamad Nasriff | 24203199 | Linear regression |

## Analyses

| | Linear regression | Logistic regression |
|---|---|---|
| Data | Dataset 1, simulated (400 workers) | Dataset 2, real survey of healthcare providers at HPUSM |
| Outcome | Quality of life (0-100) | Knowledge (good vs poor); attitude (good vs poor) |
| Interaction | Physical activity × obesity | Profession × department; knowledge × treated OKU patients |
| Code | `R/linear/` | `R/logistic/` |

The report `regression_assignment.qmd` is organised by the assignment Parts A to E. Each Part has a linear and a logistic subsection, kept in `sections/`.

## Folder structure

```
regression_assignment.qmd    main report (Parts A-E)
regression_assignment.html   rendered report (published to Posit)
sections/                    linear and logistic text for each Part
R/linear/                    Dataset 1: simulation and linear analysis
R/logistic/                  Dataset 2: setup, cleaning, EDA, models, diagnostics
data/dataset1_linear.csv     simulated Dataset 1
data/raw/                    Dataset 2 source files
docs/                        data generation notes, data dictionary, analysis plan
references.bib               references
run_all.R                    runs every script in order
manifest.json                Posit Connect Cloud manifest (static HTML)
EVALUATION.md                evaluation checklist and answer key
.claude/skills/             RREAAAPP skill for this assignment
```

## Evaluation

- [EVALUATION.md](EVALUATION.md): step-by-step checklist to re-run, compare with another AI, and check p values, interpretation and diagnostics, with the answer key for both analyses.
- [RREAAAPP skill](.claude/skills/rreaaapp-regression-group/SKILL.md): the Reason, Read, Explore, Assumptions, Analyze, Assessment, Presentation, Publish steps plus Evaluate, one line each.

## Reproduce

```r
source("run_all.R")                       # run both analyses
# then, in a terminal:
# quarto render regression_assignment.qmd
```

R 4.5.1. Packages: tidyverse, here, gtsummary, broom, corrplot, lmtest, car, performance, patchwork, plotly, knitr (linear); plus haven, janitor, skimr, naniar, gt, ggeffects, pROC, rms, scales, parameters, marginaleffects, brglm2, detectseparation, ggrepel (logistic).

## Use of generative AI

Dataset 1 was simulated with code drafted by Claude (Anthropic), then reviewed, run and checked by the group (see `docs/data_generation_dataset1.md`).
