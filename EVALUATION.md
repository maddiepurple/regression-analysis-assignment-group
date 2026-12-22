# Evaluate the Group Assignment: Simple Steps

Tick each box. If a box fails, write down what was different and why.

**Answer key source:** this answer key comes from the published report (`regression_assignment.html`, the same as the Posit link in the README). The linear part is Dataset 1 (simulated, Madiihah); the logistic part is Dataset 2 (real HPUSM survey, Yazreen).

---

## Step 1. Re-run the code in Positron
- [ ] Open the `regression-analysis-assignment-group` folder in Positron (**File > Open Folder**).
- [ ] Install the packages once in the Console:
  `install.packages(c("tidyverse", "here", "gtsummary", "broom", "corrplot", "lmtest", "car", "performance", "patchwork", "plotly", "knitr", "haven", "janitor", "skimr", "naniar", "gt", "ggeffects", "pROC", "rms", "scales", "parameters", "marginaleffects", "brglm2", "detectseparation", "ggrepel"))`
- [ ] Run `run_all.R` from the project root. It runs `R/linear/01` and `02`, then `R/logistic/01` to `09`. No errors appear.
- [ ] Open `regression_assignment.qmd` and click **Preview**. The HTML report opens without errors.
- [ ] Your numbers match the **Answer key** below (n, β or OR, 95% CI, p, R² or pseudo-R²).

## Step 2. Compare with another agentic AI
- [ ] Give another AI tool the **same data** and the **same model formulas**.
- [ ] Compare the results in this table:

| Check | This analysis | Other AI | Same? |
|---|---|---|---|
| Linear: n | 400 | | |
| Linear Model 2: interaction β (activity × obese) | 1.71, p < 0.001 | | |
| Linear: preferred model | Model 2 (partial F test p < 0.001) | | |
| Linear Model 2: adjusted R² | 0.507 | | |
| Linear Model 2: activity slope, obese (95% CI) | 4.70 (3.95, 5.44) | | |
| Linear Model 2: obese minus not obese at mean activity 5.06 (95% CI) | −2.21 (−3.98, −0.44) | | |
| Logistic: n | 258 (196 good knowledge, 62 poor; 229 good attitude, 29 poor) | | |
| Knowledge main model: doctor vs non-doctor OR | 4.90 (2.06, 12.60) | | |
| Knowledge main model: male vs female OR | 0.28 (0.14, 0.57) | | |
| Knowledge: profession × department interaction OR | 0.48, LR test p = 0.296 | | |
| Knowledge: adolescence course × treated OKU interaction OR | 3.92, LR test p = 0.153 | | |
| Knowledge main model: AUC (95% CI) | 0.757 (0.687, 0.827) | | |
| Knowledge main model: Hosmer-Lemeshow p | 0.247 | | |
| Attitude main model: good vs poor knowledge OR | 2.77 (1.16, 6.63) | | |
| Attitude: knowledge × treated OKU interaction OR | 0.78, LR test p = 0.777 | | |
| Logistic: preferred models | Main-effects models for both outcomes | | |

- [ ] If anything differs, find the reason. Common ones: a different reference group, Wald vs profile-likelihood CIs, rows kept or removed during cleaning (258 valid respondents out of 1,002 rows), or a different random seed for Dataset 1 (it must be `set.seed(2024)`).

## Step 3. Check the p values
- [ ] **p < 0.05** means **significant**. **p ≥ 0.05** means **not significant**.
- [ ] The p value tests H0: no association (β = 0, or OR = 1).
- [ ] The p value and the 95% CI agree:
  - **Linear (β):** if the CI **does not include 0**, then p < 0.05. If it **includes 0**, p ≥ 0.05.
  - **Logistic (OR):** if the CI **does not include 1**, then p < 0.05. If it **includes 1**, p ≥ 0.05. (Profile-likelihood CIs and Wald p values can disagree slightly near the boundary.)
- [ ] Very small p values are written as **p < 0.001**, never "p = 0".
- [ ] The p value is **not** the probability that H0 is true, and it does **not** show how big or important the effect is.

## Step 4. Check the interpretation
- [ ] Each covariate is called **"significantly associated"** or **"not significantly associated"**, and this matches its p value.
- [ ] The wording follows these templates:
  - **Linear, numerical X:** "For every 1-unit increase in X, mean QOL increases (or decreases) by β points (95% CI: a, b; p = …), adjusted for the other covariates."
  - **Logistic, categorical X:** "Doctors had OR times the odds of good knowledge compared with non-doctors (95% CI: a, b; p = …), adjusted for the other covariates."
  - **Categorical X:** compare with the **reference group** (not obese; female; single/others; non-doctor; surgical department; no course; never treated OKU; no OKU family member; poor knowledge).
- [ ] The direction is correct: **β > 0 or OR > 1 means higher**; **β < 0 or OR < 1 means lower**.
- [ ] **Interaction terms** are read correctly:
  - Linear: the activity slope is 2.98 for non-obese and 2.98 + 1.71 = 4.70 for obese workers. The obesity β (−10.87) is the gap **at activity 0 only**.
  - Logistic: none of the three interactions is significant, so the study **did not detect** that the associations differ between groups (not "there is no difference": the CIs are wide). Main effects are interpreted from the **main-effects models**.
- [ ] It says **"adjusted for …"** and **"associated with"**, not "causes" (Dataset 2 is cross-sectional).
- [ ] R² is the **% of variation in QOL explained**; McFadden pseudo-R² is **not** a % of variance explained.

## Step 5. Check the diagnostics are reported honestly
- [ ] **Linear Model 2:** partial F test of squared terms p = 0.165 (linearity), Shapiro-Wilk p = 0.277, Breusch-Pagan p = 0.853, Durbin-Watson = 2.00. No clear departures from the assumptions (not "all assumptions met").
- [ ] **Linear Model 1:** overall tests acceptable, but residuals trend with activity within each obesity group (r = 0.26 obese, −0.13 not obese), the sign of the omitted interaction.
- [ ] **Logistic (knowledge):** linearity in the logit for age, LRT linear vs spline p = 0.350 and Box-Tidwell p = 0.585 (met); independence by design (258 unique IDs); max VIF 1.79 (no collinearity); EPV 6.9, below the usual 10, so the model is kept small and chosen a priori; no separation in the fitted models.
- [ ] **Logistic (attitude):** only 29 poor-attitude events, so a Firth penalised model is reported as a sensitivity check (knowledge OR 2.68 vs 2.77).
- [ ] **Influence:**
  - Linear: the interaction β moves only from 1.71 to 1.64 without the Cook's-flagged points (**robust**).
  - Logistic (knowledge): 18 respondents above Cook's 4/n, 17 above the leverage cut-off, 84 with any |DFBETAS| > 2/√n. Removing them changes the size of the ORs but not their direction; department loses significance in 2 leave-one-out refits.
- [ ] Remedial measures are suggested.
- [ ] Every table and figure has a caption.

---

## Answer key: linear regression of QOL (Dataset 1, n = 400)

| Term | Model 1 β (95% CI) | p | Model 2 β (95% CI) | p | Significant in Model 2? |
|---|---|---|---|---|---|
| Years working | −0.21 (−0.28, −0.15) | < 0.001 | −0.21 (−0.27, −0.15) | < 0.001 | Yes |
| Physical activity | 3.53 (3.10, 3.96) | < 0.001 | 2.98 (2.48, 3.49) | < 0.001 | Yes |
| Obese (vs not obese) | −2.98 (−4.73, −1.23) | < 0.001 | −10.87 (−15.36, −6.38) | < 0.001 | Yes |
| Activity × obese | – | – | 1.71 (0.81, 2.61) | < 0.001 | Yes |
| R² / adjusted R² | 0.495 / 0.491 | | 0.512 / 0.507 | | |
| F statistic | 129.3, p < 0.001 | | 103.6, p < 0.001 | | |

**Model comparison:** partial F = 13.97, p < 0.001, so **Model 2 is preferred**.

**Obesity difference at a realistic activity score:** at the mean activity score (5.06), obese workers have 2.21 points lower mean QOL (95% CI 0.44 to 3.98 lower). The coefficient −10.87 is the gap at activity 0, an extrapolation.

**Robustness of the interaction:** HC3 robust 95% CI 0.78 to 2.65; without the 17 Cook's distance flags, 1.64 (0.72 to 2.56). The true simulated value, 1.5, lies inside the main 95% CI.

## Answer key: logistic regression of good knowledge (Dataset 2, n = 258, 62 poor)

| Term (vs reference) | Main model OR (95% CI) | p | Significant? |
|---|---|---|---|
| Age (per year) | 1.03 (0.98, 1.09) | 0.242 | **No** |
| Male (vs female) | 0.28 (0.14, 0.57) | < 0.001 | Yes |
| Married (vs single/others) | 4.61 (1.82, 12.20) | 0.002 | Yes |
| Doctor (vs non-doctor) | 4.90 (2.06, 12.60) | < 0.001 | Yes |
| Non-surgical (vs surgical) department | 2.04 (1.07, 3.97) | 0.032 | Yes |
| Attended adolescence course | 2.03 (0.82, 5.60) | 0.146 | **No** |
| Attended OKU course | 1.36 (0.33, 7.07) | 0.683 | **No** |
| Has treated OKU patients | 0.54 (0.27, 1.06) | 0.078 | **No** |
| Has an OKU family member | 1.03 (0.46, 2.44) | 0.945 | **No** |

| Model | AIC | McFadden R² | AUC | Interaction OR (95% CI) | LR test |
|---|---|---|---|---|---|
| Main effects | 263.6 | 0.144 | 0.757 | – | – |
| + Profession × department | 264.5 | 0.148 | 0.761 | 0.48 (0.12, 1.90) | χ²(1) = 1.09, p = 0.296 |
| + Adolescence course × treated OKU | 263.6 | 0.151 | 0.771 | 3.92 (0.60, 26.39) | χ²(1) = 2.04, p = 0.153 |

**Model comparison:** neither interaction improves the model (LR test p > 0.05, AIC no lower), so the **main-effects model is preferred**.

**Fit:** Hosmer-Lemeshow χ²(8) = 10.26, p = 0.247 (no evidence of lack of fit); bootstrap optimism-corrected calibration slope 0.75, showing some overfitting.

**Correct interpretation:** doctors had about 4.9 times the odds of good knowledge compared with non-doctors, adjusted for the other covariates. Male providers had lower odds than female providers (OR 0.28). Age, courses attended and contact with OKU patients or family were not significantly associated with knowledge.

## Answer key: logistic regression of good attitude (Dataset 2, n = 258, 29 poor)

| Term (vs reference) | Main model OR (95% CI) | p | Significant? |
|---|---|---|---|
| Good knowledge (vs poor) | 2.77 (1.16, 6.63) | 0.021 | Yes |
| Age (per year) | 1.04 (0.98, 1.11) | 0.247 | **No** |
| Male (vs female) | 0.64 (0.26, 1.61) | 0.331 | **No** |
| Doctor (vs non-doctor) | 5.60 (1.62, 26.20) | 0.013 | Yes |
| Has treated OKU patients | 2.10 (0.88, 5.29) | 0.103 | **No** |
| Has an OKU family member | 5.10 (0.97, 93.92) | 0.121 | **No** |
| Knowledge × treated OKU (interaction model) | 0.78 (0.13, 4.55) | 0.777 | **No** |
| AIC (main / interaction) | 164.3 / 166.3 | | |
| McFadden R² (main / interaction) | 0.171 / 0.172 | | |

**Correct interpretation:** providers with good knowledge had about 2.8 times the odds of a good attitude, adjusted for the other covariates. The interaction is not significant, so no difference was detected in the knowledge-attitude association by contact with OKU patients.

## Common mistakes to look for
- Reading the obesity β in linear Model 2 (−10.87) as the gap for **all** workers. It applies only at activity 0, so report the gap at the mean activity score instead (−2.21).
- Calling a non-significant interaction significant, or concluding the associations are "the same" in every group. A non-significant interaction means no difference was detected, not that there is none.
- Reading a main effect from an interaction model as the effect for **everyone**. With the interaction in the model, it is the effect in the reference group of the other variable.
- Over-reading the very wide CI for OKU family member (0.97 to 93.92) or other sparse cells as strong effects.
- Writing "p = 0.000" instead of "p < 0.001".
- Reporting β for the logistic model without converting it to OR, or reporting OR for the linear model.
- Saying knowledge "causes" a good attitude. The data are cross-sectional, so the right wording is "is associated with".
- Calling pseudo-R² "the % of variation explained", or reading Hosmer-Lemeshow p < 0.05 as good fit (it means poor fit).
