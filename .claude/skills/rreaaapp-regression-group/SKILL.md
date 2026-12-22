---
name: rreaaapp-regression-group
description: RREAAAPP steps for the group regression assignment in R - linear regression of QOL (simulated Dataset 1) and logistic regression of knowledge and attitude towards adolescents with intellectual disability (real HPUSM survey, Dataset 2), each with and without interaction, plus evaluation steps. Use when working on, re-running or checking regression-analysis-assignment-group.
---

# Skills: RREAAAPP (Group Regression Assignment: Linear + Logistic with Interaction)

**Reason:** linear - outcome qol (0-100, continuous), covariates years_working, phys_activity, obesity, interaction phys_activity × obesity; logistic - outcomes knowledge and attitude (good vs poor), knowledge covariates age, gender, marital_gp, prof_gp, dept_group, adolescence_course, oku_course, treat_oku, family_oku, interactions prof_gp × dept_group and adolescence_course × treat_oku; attitude covariates knowledge_f, age, gender, prof_gp, treat_oku, family_oku, interaction knowledge_f × treat_oku; main-effects model vs model with interaction, using R

**Read:** Dataset 1 - simulate with `R/linear/01_generate_data.R` (`set.seed(2024)`, n = 400), read `data/dataset1_linear.csv`; Dataset 2 - read `data/raw/FINALIZED DATA KA IDA.sav` with `haven`, clean with `R/logistic/02_import_clean.R` (drop empty rows, 258 respondents), set reference groups (not obese; female, single/others, non-doctor, surgical, no, poor knowledge)

**Explore:** mean, SD, median, IQR, n (%) (`tbl_summary`), histograms, box plots by group, scatter plots, bar plots, correlation matrix (`corrplot` for Dataset 1, Pearson and Spearman for Dataset 2, r > 0.7 = collinearity concern)

**Assumptions:** linear - linearity, normality of residuals, equal variance, independence; logistic - linearity in the logit, independence, no multicollinearity, events per variable, no separation

**Analyze:** linear `lm()` Model 1 and Model 2, compare with `anova()` (partial F test); logistic `glm(family = binomial)` main and interaction models, compare with `anova(test = "LRT")`, AIC and McFadden R², AUC with 95% CI (`pROC`), Hosmer-Lemeshow, bootstrap validation (`rms::validate`), Firth sensitivity for the attitude model (`brglm2`, few events)

**Assessment:** linear - `plot(model)`, residuals vs covariates, partial F test of squared terms, `shapiro.test`, `lmtest::bptest`, `lmtest::dwtest`; logistic - Box-Tidwell and spline LRT, binned-logit plot, VIF (`car::vif`, > 5 concern, > 10 serious), separation check (`detectseparation`); both - Cook's distance (> 4/n), |DFBETAS| (> 2/√n), leverage (> 2(k+1)/n), refit without flagged points, compare, suggest remedial measures

**Presentation:** linear - gtsummary `tbl_regression` + `add_glance_table` + `tbl_merge` (β, SE, 95% CI, p, R², adjusted R², F), group-specific slopes with 95% CI (`vcov`), interaction plot of predicted QOL vs activity by obesity (`ggplot2`, `plotly`); logistic - coefficient, SE, OR, 95% CI, p, AIC, McFadden R², conditional ORs within each group, predicted probability plots by group (`ggeffects`); report Parts A to E with a linear and a logistic subsection each (`sections/`), captions on every table and figure

**Publish:** render `regression_assignment.qmd`, regenerate `manifest.json` (`rsconnect::writeManifest`, static HTML), ask before pushing to GitHub (maddiepurple/regression-analysis-assignment-group), Posit Connect Cloud republishes automatically on push, visibility Public, GitHub and Posit links in the report and README

## Evaluate

**Re-run:** open the project in Positron, run `run_all.R`, render the .qmd, no errors, numbers match the answer key in `EVALUATION.md`

**Compare:** give another agentic AI the same data and model formulas, compare n, β / OR, 95% CI, p values, R² / pseudo-R², preferred model, find the reason for any difference (reference group, cleaning, seed, Wald vs profile CI)

**p value:** p < 0.05 = significant, p ≥ 0.05 = not significant, β: 95% CI excludes 0 = p < 0.05, OR: 95% CI excludes 1 = p < 0.05, write p < 0.001 (not p = 0), p is not the probability that H0 is true

**Interpretation:** "significantly associated" or "not significantly associated" must match the p value, β > 0 or OR > 1 = higher, β < 0 or OR < 1 = lower, say "adjusted for other covariates", say "associated with" (not "causes"), linear reports β, logistic reports OR, read interactions correctly (main effect = effect in the reference group only; non-significant interaction = "no difference detected", not "no difference"; interpret the main-effects model)

**Honesty:** report assumption test results, EPV, sparse cells, collinearity, influential observations, the refit without them and possible remedies

Worked example: `regression_assignment.qmd` · Full checklist and answer key: `EVALUATION.md`
