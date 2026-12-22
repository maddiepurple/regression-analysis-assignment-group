# Data dictionary

Source file: `data/raw/FINALIZED DATA KA IDA.sav` (SPSS). Analysis file: `data/processed/knowledge_clean.csv` (and `.rds`, which keeps factor levels and labels).
The SPSS variable and value labels are exported automatically to `docs/spss_codebook.csv` by `R/logistic/01_generate_data.R`.

| Clean name | SPSS name | Type | Coding in analysis (reference first) | Role |
|---|---|---|---|---|
| `id` | ID | Integer | Respondent identifier (1-258) | Identifier |
| `knowledge` | KNOWLEDGE | Binary (0/1) | 0 = Poor, 1 = Good (event) | **Outcome 1** |
| `knowledge_f` | KNOWLEDGE | Factor | Poor, Good | Outcome 1 as a factor; **predictor in the attitude model** |
| `age` | AGE | Continuous | Years (27-59) | Predictor / confounder |
| `years_service` | YEARSOFSERVICES | Continuous | Years (1-35) | Sensitivity analysis only (r = 0.93 with age) |
| `gender` | GENDER | Factor | Female, Male | Predictor / confounder |
| `marital_status` | MARITALSTATUS | Factor | Single, Married, Others | Descriptive only |
| `marital_gp` | MARITAL_GP | Factor | Single/others, Married | Predictor / confounder |
| `edu_gp` | EDU_GP | Factor | Certificate (Sijil), Diploma, Degree and above | Univariable and sensitivity analysis only (all doctors have a degree) |
| `prof_gp` | PROF_GP3 | Factor | Non-doctor, Doctor | Predictor; effect modifier |
| `dept_group` | DEPT_GROUP | Factor | Surgical, Non-surgical | Predictor; effect modifier |
| `adolescence_course` | ADOLESCENCECOURSE | Factor | No, Yes | Predictor (training) |
| `oku_course` | OKUCOURSE | Factor | No, Yes | Predictor (training) |
| `treat_oku` | TREATOKU | Factor | No, Yes | Predictor (clinical experience); effect modifier |
| `family_oku` | FAMILYOKU | Factor | No, Yes | Predictor (personal exposure) |
| `attitude` | ATTITUDE | Factor | Poor, Good | Outcome 2 as a factor, for tables and plots |
| `attitude_bin` | ATTITUDE | Binary (0/1) | 0 = Poor, 1 = Good (event) | **Outcome 2** |

Removed from the analysis file:

| SPSS name | Reason |
|---|---|
| PRE_1, PRE_2, PRE_3, PRE_4 | "Predicted probability" columns saved by SPSS from earlier regression runs: model output, not data |

OKU = *Orang Kurang Upaya* (persons with disabilities); the study concerns adolescents with intellectual disability. The knowledge and attitude categories were supplied already dichotomised from percentage scores; the original scores and cut-off are not in the file.
