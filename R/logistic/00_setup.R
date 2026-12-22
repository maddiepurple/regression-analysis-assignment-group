# =============================================================================
# 00_setup.R
# Shared packages, paths, plotting theme and helper functions.
# Every other script sources this file first, so each script can also be run
# on its own from a fresh R session (working directory = project root).
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)   # dplyr, ggplot2, tidyr, readr, purrr, forcats, stringr
  library(haven)       # read SPSS .sav files
  library(janitor)     # clean_names(), tabyl()
  library(skimr)       # skim() data overview
  library(naniar)      # missing-data summaries
  library(gtsummary)   # Table 1 / Table 2 / regression tables
  library(gt)          # table rendering
  library(broom)       # tidy model output
  library(car)         # vif()
  library(performance) # pseudo-R2, Hosmer-Lemeshow
  library(ggeffects)   # predicted probabilities for interaction plots
  library(pROC)        # ROC curves and AUC
  library(rms)         # bootstrap internal validation
  library(splines)     # natural splines for linearity checks
  library(patchwork)   # combine ggplots
  library(scales)
})

# ---- Paths (relative to the project root) -----------------------------------
path_raw       <- file.path("data", "raw", "FINALIZED DATA KA IDA.sav")
path_raw_csv   <- file.path("data", "raw", "knowledge_raw.csv")
path_clean_csv <- file.path("data", "processed", "knowledge_clean.csv")
path_clean_rds <- file.path("data", "processed", "knowledge_clean.rds")
dir_tab        <- file.path("outputs", "tables")
dir_fig        <- file.path("outputs", "figures")
dir_mod        <- file.path("outputs", "models")
for (d in c(dir_tab, dir_fig, dir_mod, file.path("data", "processed"))) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

# ---- Analysis constants -----------------------------------------------------
alpha      <- 0.05
conf_level <- 0.95
seed       <- 20261221

# ---- Plot theme and colours (consistent across all figures) -----------------
col_outcome <- c("Poor" = "#C8553D", "Good" = "#2D6A8F")
col_main    <- "#2D6A8F"
col_accent  <- "#C8553D"

theme_report <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1),
      plot.subtitle    = element_text(colour = "grey30"),
      plot.caption     = element_text(colour = "grey40", hjust = 0),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      strip.text       = element_text(face = "bold")
    )
}
theme_set(theme_report())

save_fig <- function(plot, name, width = 7, height = 4.5) {
  ggsave(file.path(dir_fig, paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "white")
  invisible(plot)
}

save_gt <- function(gt_tbl, name) {
  gt::gtsave(gt_tbl, file.path(dir_tab, paste0(name, ".html")))
  invisible(gt_tbl)
}

# Format a p-value for text: "< 0.001" or 3 decimals
fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))

# McFadden's pseudo-R2 = 1 - logLik(model) / logLik(intercept-only model),
# with the null model fitted to the same observations
mcfadden_r2 <- function(model) {
  null <- glm(model$y ~ 1, family = binomial)
  as.numeric(1 - logLik(model) / logLik(null))
}

# Odds ratio with a Wald 95% CI from a linear combination of coefficients
# (used for conditional effects in interaction models)
lincom_or <- function(model, weights, label) {
  b  <- coef(model)
  v  <- vcov(model)
  w  <- setNames(rep(0, length(b)), names(b))
  w[names(weights)] <- weights
  est <- sum(w * b)
  se  <- sqrt(as.numeric(t(w) %*% v %*% w))
  z   <- est / se
  tibble(
    contrast = label, log_or = est, se = se,
    or = exp(est), or_low = exp(est - qnorm(0.975) * se),
    or_high = exp(est + qnorm(0.975) * se),
    p = 2 * pnorm(-abs(z))
  )
}

# Variable labels used in tables and figures
var_labels <- list(
  age                = "Age (years)",
  years_service      = "Years of service",
  gender             = "Gender",
  marital_status     = "Marital status (original 3 groups)",
  marital_gp         = "Marital status",
  adolescence_course = "Attended adolescence course",
  oku_course         = "Attended OKU course",
  treat_oku          = "Has treated OKU patients",
  family_oku         = "Has an OKU family member",
  dept_group         = "Department",
  edu_gp             = "Highest education",
  prof_gp            = "Profession",
  attitude           = "Attitude towards OKU",
  knowledge          = "Knowledge"
)

# ---- Model specification (shared by scripts 04-08) ---------------------------
# Predictors chosen a priori on subject-matter grounds (see docs/analysis_plan.md),
# not by univariable p-values. Years of service and education are left out of
# the main model because of structural collinearity (age r = 0.93 with years
# of service; every doctor has a degree). They are used in sensitivity models.
main_predictors <- c("age", "gender", "marital_gp", "prof_gp", "dept_group",
                     "adolescence_course", "oku_course", "treat_oku",
                     "family_oku")
univ_predictors <- c("age", "years_service", "gender", "marital_gp", "edu_gp",
                     "prof_gp", "dept_group", "adolescence_course",
                     "oku_course", "treat_oku", "family_oku")
f_main <- reformulate(main_predictors, response = "knowledge")
# Primary interaction: profession x department
f_int1 <- update(f_main, . ~ . + prof_gp:dept_group)
# Secondary (exploratory) interaction: adolescence course x treated OKU patients
f_int2 <- update(f_main, . ~ . + adolescence_course:treat_oku)

# ---- Outcome 2: attitude ------------------------------------------------------
# Attitude (1 = good, 0 = poor) has only 29 poor-attitude events, so its model
# is kept small (6 parameters) and chosen a priori:
#   knowledge  - the exposure of main interest (knowledge -> attitude)
#   age, gender - demographic confounders
#   prof_gp    - professional training
#   treat_oku, family_oku - contact with persons with disabilities (contact
#                hypothesis: contact is linked to more positive attitudes)
# Education is not added (every doctor has a degree), nor marital status
# (only 1 single/other respondent had a poor attitude).
att_predictors      <- c("knowledge_f", "age", "gender", "prof_gp",
                         "treat_oku", "family_oku")
att_univ_predictors <- c("knowledge_f", univ_predictors)
f_att_main <- reformulate(att_predictors, response = "attitude_bin")
# Interaction: does the knowledge-attitude association differ by clinical
# contact with OKU patients?
f_att_int  <- update(f_att_main, . ~ . + knowledge_f:treat_oku)
var_labels$knowledge_f  <- "Knowledge"
var_labels$attitude_bin <- "Attitude"

# ---- Generic helpers used for both outcomes ---------------------------------
# Tidy a binomial glm with ORs; profile-likelihood CIs by default, Wald if asked
tidy_or_glm <- function(m, profile = TRUE) {
  ci <- if (profile) suppressMessages(confint(m, level = conf_level)) else
    confint.default(m, level = conf_level)
  ci <- matrix(ci, ncol = 2, dimnames = list(names(coef(m)), NULL))
  broom::tidy(m) |>
    mutate(conf.low = ci[term, 1], conf.high = ci[term, 2],
           or = exp(estimate), or_low = exp(conf.low), or_high = exp(conf.high))
}

# Readable label for a model term, e.g. "Profession: Doctor vs Non-doctor"
term_label_generic <- function(term, data, predictors) {
  purrr::map_chr(term, function(t) {
    if (t == "(Intercept)") return("Intercept")
    if (grepl(":", t)) return(paste("Interaction:", t))
    v <- predictors[startsWith(t, predictors)]
    v <- v[which.max(nchar(v))]
    if (!is.factor(data[[v]])) return(paste0(var_labels[[v]], " (per year)"))
    paste0(var_labels[[v]], ": ", sub(paste0("^", v), "", t), " vs ",
           levels(data[[v]])[1])
  })
}

# Fit one univariable model per predictor and tidy the results
run_univariable <- function(data, outcome, predictors) {
  models <- purrr::set_names(predictors) |>
    purrr::map(~ glm(reformulate(.x, response = outcome), data = data,
                     family = binomial(link = "logit")))
  tidy <- purrr::imap_dfr(models, function(m, v) {
    tidy_or_glm(m) |>
      filter(term != "(Intercept)") |>
      mutate(variable = v, label = var_labels[[v]],
             level = if (is.factor(data[[v]])) sub(paste0("^", v), "", term) else "per 1-year increase",
             reference = if (is.factor(data[[v]])) levels(data[[v]])[1] else NA_character_,
             n = nobs(m), aic = AIC(m), mcfadden = mcfadden_r2(m),
             lrt_p = anova(m, test = "LRT")$`Pr(>Chi)`[2])
  })
  list(models = models, tidy = tidy)
}

# gt table in the Table 3 / Table 4 layout
or_gt <- function(tidy, data, predictors, or_name = "Crude OR", drop_intercept = TRUE) {
  tidy |>
    filter(!(drop_intercept & term == "(Intercept)")) |>
    mutate(Predictor = term_label_generic(term, data, predictors),
           OR = ifelse(term == "(Intercept)", NA, or),
           `95% CI (OR)` = ifelse(term == "(Intercept)", "",
                                  sprintf("%.2f to %.2f", or_low, or_high)),
           `P-value` = fmt_p(p.value)) |>
    select(Predictor, Coefficient = estimate, `Std. error` = std.error,
           OR, `95% CI (OR)`, `P-value`) |>
    rename(!!or_name := OR) |>
    gt() |>
    fmt_number(c(Coefficient, `Std. error`, !!or_name), decimals = 3) |>
    sub_missing(missing_text = "")
}
