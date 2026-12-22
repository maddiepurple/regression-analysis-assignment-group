# Data Generation Process

This document explains how the data for Part A were obtained. Dataset 1 (linear regression) is simulated. Dataset 2 (logistic regression) is **real MPH dissertation data**, replacing the simulated dataset the brief describes.

## Tool
- **Generative AI:** Claude (Anthropic) drafted the R simulation code from the assignment specification.
- **Group review:** the group checked that every variable, range and interaction matched the brief, ran the code, and checked the outputs (ranges, proportions and recovery of the true parameters).
- **Script:** `R/01_generate_data.R`
- **Reproducibility:** `set.seed(2024)`. Running the script always gives the same data.

## Prompt summary given to the AI
> Simulate a dataset of 400 observations in R with a continuous outcome `qol` (0-100) and covariates `years_working` (0-40), `phys_activity` (0-10) and `obesity` ("obese" / "not obese"). Include a `phys_activity × obesity` interaction. Use realistic, justified parameters and keep the code simple and commented.

## Covariates

| Variable | Distribution | Reason |
|---|---|---|
| `years_working` | Uniform(0, 40), rounded to 1 dp | Workers at any stage of a 40-year career |
| `phys_activity` | Normal(5, 2), kept within 0-10, rounded to 1 dp | Most people moderately active; extremes are rare |
| `obesity` | Bernoulli with P(obese) = logistic(−0.85 − 0.35 × (activity − 5)) | About 30% obese (a plausible prevalence for a working population); less active people are more likely to be obese, which adds a realistic mild correlation |

## Dataset 1: linear regression (`data/dataset1_linear.csv`)

```
qol = 55 − 0.25·years_working + 3·phys_activity − 10·obese + 1.5·phys_activity·obese + ε
ε ~ Normal(0, 8); qol kept within 0-100
```

| Parameter | Value | Meaning |
|---|---|---|
| Intercept | 55 | Mean QOL of a non-obese new worker with zero activity |
| years_working | −0.25 | QOL falls 2.5 points per 10 years (work strain) |
| phys_activity | +3 | QOL rises 3 points per activity point (non-obese) |
| obese | −10 | Obese workers start 10 points lower at zero activity |
| phys_activity × obese | +1.5 | Activity helps obese workers **more** (4.5 points per activity point) |
| Residual SD | 8 | Moderate noise, so R² is about 0.5 (realistic for health data) |

## Dataset 2: logistic regression (real data, kept private)

- **Source:** MPH dissertation of Dr. Madiihah binti Mohamad Nasriff, *Poor sleep quality among government retirees in Kelantan*.
- **Design:** cross-sectional; self-administered online questionnaire; availability sampling; January to June 2026; n = 391.
- **Instruments:** PSQI (Malay version) and DASS-21.
- **Ethics:** JEPeM USM (USM/JEPeM/KK/25110969); NMRR ID-25-03756-YLH.
- **Privacy:** the raw export (`data/private/DATA MPH final (version 1).xlsx`) and the cleaned file (`data/private/dataset2_sleep.csv`) are git-ignored and **not** in the public repository. Data are available from the authors on request.
- **Cleaning script:** `R/00_prepare_sleep_data.R` selects the analysis variables and recodes them as in the dissertation.

| Column | Type | Coding |
|---|---|---|
| `poor_sleep` | factor | "good" (PSQI 0-5, reference), "poor" (PSQI > 5) |
| `age` | numeric | years |
| `education` | factor | "certificate and below" (reference), "diploma and above" |
| `chronic` | factor | chronic non-communicable disease: "no" (reference), "yes" |
| `depression`, `anxiety`, `stress` | numeric | DASS-21 subscale scores |

Result: 116 of 391 (29.7%) have poor sleep quality; no missing values.

## Dataset 1 data dictionary

| Column | Type | Values |
|---|---|---|
| `id` | integer | 1-400 |
| `qol` | numeric | 0-100 |
| `years_working` | numeric | 0-40 |
| `phys_activity` | numeric | 0-10 |
| `obesity` | factor | "not obese" (reference), "obese" |

## Checks performed
- All ranges are within the specification (see `summary()` output in the script).
- Obesity: 31%.
- The fitted models recover the true parameters: every 95% CI contains the true value (report, recovery table in Part C).
- Design choice: the activity values kept within 0-10 create small spikes at 0 and 10. This is acceptable and is noted in the report.
