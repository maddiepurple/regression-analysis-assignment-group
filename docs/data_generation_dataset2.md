# Data generation and preparation

## No simulated data

This project analyses a **real dataset** supplied by the group (`FINALIZED DATA KA IDA.sav`). No data were simulated, so there is no outcome-generating mechanism, seed or simulation parameter to report. The script `R/logistic/01_generate_data.R` keeps its name because the assignment's required structure lists it. It does three things:

1. Records the MD5 checksum of the untouched raw file in `data/raw/RAW_FILE_CHECKSUM.txt`, so any later change to it can be detected.
2. Writes a plain CSV copy of all raw rows and columns (`data/raw/knowledge_raw.csv`, codes unchanged).
3. Exports the SPSS variable and value labels to `docs/spss_codebook.csv`.

The raw `.sav` file is never modified.

## Cleaning steps (`R/logistic/02_import_clean.R`)

| Step | Decision | Reason |
|---|---|---|
| 1 | Removed 744 rows in which every variable is blank | SPSS padding rows; they contain no respondent |
| 2 | Removed PRE_1 to PRE_4 | Saved predicted probabilities from earlier models; including them would leak the outcome |
| 3 | Converted categorical codes to factors with explicit reference levels | Makes model coefficients interpretable (see `docs/data_dictionary.md`) |
| 4 | Kept MARITAL_GP as supplied | It merges the 5 "Others" respondents with "Single" |
| 5 | Kept the 20 rows whose profile matches another row | Distinct IDs; with mostly binary variables, identical profiles occur by chance |
| 6 | No imputation | After step 1 there are no missing values (258 complete cases) |
| 7 | No outliers removed | All values are within valid ranges; influential points are handled by sensitivity analysis, not deletion |

Validation checks (all passed) are saved in `outputs/tables/cleaning_checks.csv`: no duplicate IDs, ages within 18-70, service within 0-45 years, no one starting work before 18, outcome coded only 0/1.

## Missing-data strategy

After the empty padding rows are removed, no values are missing. A complete-case analysis therefore uses every respondent, and all models are fitted to the same 258 observations, so likelihood-ratio tests between nested models are valid. If missing values had been present, the plan was to examine their pattern with `naniar` and use multiple imputation rather than mean or median replacement.
