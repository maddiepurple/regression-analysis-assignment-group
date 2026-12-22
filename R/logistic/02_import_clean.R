# =============================================================================
# 02_import_clean.R
# PHASE 2 (READ): import, inspect, clean and validate the dataset.
# Input : data/raw/FINALIZED DATA KA IDA.sav   (never modified)
# Output: data/processed/knowledge_clean.csv / .rds, cleaning log tables
# =============================================================================

source(file.path("R", "logistic", "00_setup.R"))

# ---- 1. Import ---------------------------------------------------------------
raw <- haven::read_sav(path_raw)
raw_dims <- dim(raw)

# ---- 2. Inspect: empty rows ----------------------------------------------------
# The SPSS file contains trailing rows in which every variable is missing.
all_missing <- apply(raw, 1, function(r) all(is.na(r)))
n_empty_rows <- sum(all_missing)

dat0 <- raw[!all_missing, ] |> haven::zap_labels() |> janitor::clean_names()

# ---- 3. Drop derived columns ---------------------------------------------------
# PRE_1 ... PRE_4 are "Predicted probability" columns saved by SPSS from
# earlier regression runs. They are model outputs, not measured data, and
# would leak information about the outcome, so they are removed.
derived_cols <- grep("^pre_", names(dat0), value = TRUE)
dat0 <- dat0 |> select(-all_of(derived_cols))

# ---- 4. Validity checks --------------------------------------------------------
checks <- tibble(
  check = c(
    "Rows in raw file",
    "Completely empty rows removed",
    "Valid respondent rows",
    "Duplicate respondent IDs",
    "Rows identical on every variable except ID",
    "Age outside 18-70 years",
    "Years of service < 0 or > 45",
    "Implied age at starting service < 18 years",
    "Missing values in any analysis variable",
    "Outcome (KNOWLEDGE) values other than 0/1",
    "Outcome (ATTITUDE) values other than 0/1"
  ),
  result = c(
    raw_dims[1],
    n_empty_rows,
    nrow(dat0),
    sum(duplicated(dat0$id)),
    sum(duplicated(select(dat0, -id))),
    sum(dat0$age < 18 | dat0$age > 70, na.rm = TRUE),
    sum(dat0$yearsofservices < 0 | dat0$yearsofservices > 45, na.rm = TRUE),
    sum(dat0$age - dat0$yearsofservices < 18, na.rm = TRUE),
    sum(is.na(dat0)),
    sum(!dat0$knowledge %in% c(0, 1)),
    sum(!dat0$attitude %in% c(0, 1))
  )
)
print(checks)

# Rows that share an identical profile with another respondent are kept:
# they have distinct IDs, and with mostly binary variables plus integer age
# and service years, identical profiles are expected by chance in n = 258.
dup_profiles <- dat0 |>
  group_by(across(-id)) |>
  filter(n() > 1) |>
  ungroup() |>
  arrange(age, yearsofservices)

# ---- 5. Recode: factors with explicit reference categories --------------------
yn <- function(x) factor(x, levels = c(0, 1), labels = c("No", "Yes"))

dat <- dat0 |>
  transmute(
    id                 = as.integer(id),
    # Outcome: 1 = GOOD knowledge (event), 0 = POOR knowledge
    knowledge          = as.integer(knowledge),
    knowledge_f        = factor(knowledge, levels = c(0, 1),
                                labels = c("Poor", "Good")),
    age                = as.numeric(age),
    years_service      = as.numeric(yearsofservices),
    gender             = factor(gender, levels = c(0, 1),
                                labels = c("Female", "Male")),
    marital_status     = factor(maritalstatus, levels = c(0, 1, 2),
                                labels = c("Single", "Married", "Others")),
    # MARITAL_GP in the source file merges "Others" (n = 5) with "Single"
    marital_gp         = factor(marital_gp, levels = c(0, 1),
                                labels = c("Single/others", "Married")),
    adolescence_course = yn(adolescencecourse),
    oku_course         = yn(okucourse),
    treat_oku          = yn(treatoku),
    family_oku         = yn(familyoku),
    dept_group         = factor(dept_group, levels = c(0, 1),
                                labels = c("Surgical", "Non-surgical")),
    edu_gp             = factor(edu_gp, levels = c(0, 1, 2),
                                labels = c("Certificate (Sijil)", "Diploma",
                                           "Degree and above")),
    prof_gp            = factor(prof_gp3, levels = c(0, 1),
                                labels = c("Non-doctor", "Doctor")),
    attitude           = factor(attitude, levels = c(0, 1),
                                labels = c("Poor", "Good")),
    # Outcome 2: 1 = GOOD attitude (event), 0 = POOR attitude
    attitude_bin       = as.integer(attitude == "Good")
  )

# Attach variable labels (used by gtsummary)
for (v in intersect(names(var_labels), names(dat))) {
  attr(dat[[v]], "label") <- var_labels[[v]]
}

# ---- 6. Missing data -----------------------------------------------------------
missing_summary <- naniar::miss_var_summary(dat)
n_complete <- sum(complete.cases(dat))
# Strategy: after removing the empty rows there are no missing values, so a
# complete-case analysis uses all 258 respondents and no imputation is needed.

# ---- 7. Structural relationships found during inspection ---------------------
edu_by_prof <- table(Education = dat$edu_gp, Profession = dat$prof_gp)
cor_age_service <- cor(dat$age, dat$years_service)

# ---- 8. Save ---------------------------------------------------------------------
readr::write_csv(dat, path_clean_csv)
saveRDS(dat, path_clean_rds)
readr::write_csv(checks, file.path(dir_tab, "cleaning_checks.csv"))
readr::write_csv(missing_summary, file.path(dir_tab, "missing_summary.csv"))

message("Clean data: ", nrow(dat), " rows x ", ncol(dat), " columns saved.")
