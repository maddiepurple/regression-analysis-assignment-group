# Statistical analysis plan

## Study

Knowledge and attitude of healthcare providers towards adolescents with intellectual disability in outpatient clinics, Hospital Pakar Universiti Sains Malaysia (HPUSM). Course GDT500 Analisa Pelbagai Variabel (Multivariable Analysis).

## Research questions

1. Which demographic, professional and training characteristics are associated with good (vs poor) knowledge?
2. Which characteristics, including knowledge, are associated with a good (vs poor) attitude?

Knowledge and attitude are analysed as two separate binary outcomes.

## Outcome and predictors

- **Outcome 1:** `knowledge` (1 = good, 0 = poor).
- **Outcome 2:** `attitude_bin` (1 = good, 0 = poor); knowledge is a predictor.
- **Continuous:** age; years of service (sensitivity only).
- **Categorical:** gender, marital status, profession, department, education (univariable and sensitivity only), adolescence course, OKU course, treated OKU patients, OKU family member.
- **Potential confounders:** age, gender, marital status (related both to professional background and to knowledge).
- **Potential effect modifiers:** department (for profession) and treated OKU patients (for training).

## Hypotheses

For each coefficient: H0: beta_j = 0 vs H1: beta_j != 0. For each interaction: H0: beta_int = 0 vs H1: beta_int != 0. Two-sided tests, alpha = 0.05, 95% confidence intervals.

## Models

| Model | Formula |
|---|---|
| Univariable | `knowledge ~ x` for each of 11 predictors |
| Multiple (main) | `knowledge ~ age + gender + marital_gp + prof_gp + dept_group + adolescence_course + oku_course + treat_oku + family_oku` |
| Interaction 1 (primary) | main + `prof_gp:dept_group` |
| Interaction 2 (secondary) | main + `adolescence_course:treat_oku` |
| Sensitivity | main with years of service instead of age; main with education instead of profession |
| Attitude univariable | `attitude_bin ~ x` for knowledge and the 11 other predictors |
| Attitude multiple | `attitude_bin ~ knowledge_f + age + gender + prof_gp + treat_oku + family_oku` (29 events, so 6 a priori parameters) |
| Attitude interaction | attitude main + `knowledge_f:treat_oku` |
| Attitude sensitivity | Firth penalised regression (`brglm2`); leave-one-out over influential points |

Predictors were chosen a priori on subject-matter grounds, **not** by univariable p-values. Years of service and education were excluded from the main model because of structural collinearity with age (r = 0.93) and profession (every doctor has a degree). The OKU course x treated OKU interaction was planned but not fitted because it shows quasi-complete separation (an empty cell).

## Methods by phase

| Phase | Methods | Script |
|---|---|---|
| Read | Import with `haven`, validation checks, factor coding, missing-data review | `02_import_clean.R` |
| Explore | Summary statistics, Table 1 and Table 2 (`gtsummary`), histograms, box plots, scatter plot, bar plots, Pearson and Spearman correlation heatmap | `03_eda.R` |
| Assume | Binary outcome; linearity in the logit (natural spline LRT, Box-Tidwell, binned-logit plot); independence (design); VIF/GVIF; events per variable; sparse cells; separation (`detectseparation`); convergence; extreme fitted probabilities | `04_assumptions.R` |
| Apply | Univariable and multiple `glm(family = binomial)`; profile-likelihood CIs; type II LR tests; crude-vs-adjusted change-in-estimate; interaction models; conditional ORs; predicted probabilities (`ggeffects`, marginal standardisation) | `05`-`07` |
| Assess | Cook's distance (4/n), DFBETAS (2/sqrt(n)), leverage (2p/n), standardised residuals; sensitivity refits (strict cut-off and leave-one-out); AIC, McFadden/Nagelkerke/Tjur R2, Hosmer-Lemeshow, ROC/AUC (DeLong), calibration plot, Brier score; bootstrap optimism correction (500 resamples, `rms::validate`) | `08_diagnostics.R` |
| Present | Tables 1-5, figures, Quarto report | `09_tables_figures.R`, `reports/regression_analysis.qmd` |

## Model selection

The preferred model is chosen on fit (AIC, likelihood-ratio tests of nested models fitted to identical observations), discrimination, calibration, parsimony and interpretability, never on the smallest p-value.
