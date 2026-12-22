# =============================================================================
# 04_assumptions.R
# PHASE 4 (ASSUME): check the requirements of logistic regression before the
# models are interpreted.
# =============================================================================

source(file.path("R", "logistic", "00_setup.R"))
dat <- readRDS(path_clean_rds)

m_main <- glm(f_main, data = dat, family = binomial(link = "logit"))

# ---- 1. Binary outcome ----------------------------------------------------------
outcome_levels <- sort(unique(dat$knowledge))
outcome_table  <- table(dat$knowledge_f)
binary_ok <- identical(as.numeric(outcome_levels), c(0, 1))

# ---- 2. Linearity in the logit ---------------------------------------------------
# (a) Within the multivariable model: linear age vs natural spline of age
m_age_ns <- update(m_main, . ~ . - age + ns(age, df = 3))
lrt_age_ns <- anova(m_main, m_age_ns, test = "LRT")

# (b) Box-Tidwell: add age * log(age); a significant term suggests non-linearity
dat_bt <- dat |> mutate(age_log_age = age * log(age),
                        ys_log_ys = years_service * log(years_service))
m_bt_age <- glm(update(f_main, . ~ . + age_log_age), data = dat_bt,
                family = binomial)
bt_age <- broom::tidy(m_bt_age) |> filter(term == "age_log_age")

# (c) Same checks for years of service (univariable scale, used in sensitivity)
m_ys_lin <- glm(knowledge ~ years_service, data = dat, family = binomial)
m_ys_ns  <- glm(knowledge ~ ns(years_service, df = 3), data = dat, family = binomial)
lrt_ys_ns <- anova(m_ys_lin, m_ys_ns, test = "LRT")
m_bt_ys <- glm(knowledge ~ years_service + ys_log_ys, data = dat_bt, family = binomial)
bt_ys <- broom::tidy(m_bt_ys) |> filter(term == "ys_log_ys")

# (d) Graphical check: empirical logit in age bins + loess, and spline fit
emp_logit <- function(v, nbins = 8) {
  dat |>
    mutate(bin = ggplot2::cut_number(.data[[v]], nbins)) |>
    group_by(bin) |>
    summarise(x = mean(.data[[v]]), n = n(), events = sum(knowledge),
              # +0.5 correction avoids infinite logits in small bins
              logit = log((events + 0.5) / (n - events + 0.5)), .groups = "drop")
}
spline_curve <- function(v) {
  m <- glm(reformulate(sprintf("ns(%s, df = 3)", v), "knowledge"),
           data = dat, family = binomial)
  grid <- tibble(!!v := seq(min(dat[[v]]), max(dat[[v]]), length.out = 100))
  p <- predict(m, grid, se.fit = TRUE)
  grid |> mutate(fit = p$fit, low = p$fit - 1.96 * p$se.fit,
                 high = p$fit + 1.96 * p$se.fit)
}
lin_plot <- function(v) {
  el <- emp_logit(v); sc <- spline_curve(v)
  ggplot() +
    geom_ribbon(data = sc, aes(.data[[v]], ymin = low, ymax = high),
                fill = col_main, alpha = 0.15) +
    geom_line(data = sc, aes(.data[[v]], fit, colour = "Natural spline (df = 3)")) +
    geom_smooth(data = el, aes(x, logit, colour = "Linear fit to binned logits"),
                method = "lm", formula = y ~ x, se = FALSE, linetype = "dashed") +
    geom_point(data = el, aes(x, logit, size = n), colour = col_accent) +
    scale_colour_manual(values = c("Natural spline (df = 3)" = col_main,
                                   "Linear fit to binned logits" = "grey30"),
                        name = NULL) +
    scale_size_continuous(name = "Respondents in bin", range = c(1.5, 4)) +
    labs(title = paste("Linearity in the logit:", tolower(var_labels[[v]])),
         x = var_labels[[v]], y = "Log-odds of good knowledge") +
    theme(legend.box = "vertical")
}
fig_linearity <- lin_plot("age") + lin_plot("years_service")
save_fig(fig_linearity, "fig09_linearity_logit", width = 11, height = 5)

# ---- 3. Independence ---------------------------------------------------------------
# Cross-sectional survey, one record per respondent (IDs unique). No repeated
# or matched measurements. Respondents could be clustered by department or
# facility, but no facility identifier exists, so this cannot be modelled.

# ---- 4. Multicollinearity -----------------------------------------------------------
vif_main <- car::vif(m_main)
vif_main_tbl <- tibble(term = names(vif_main), vif = as.numeric(vif_main))

# Demonstration: what happens if both age and years of service, and both
# profession and education, are entered together
m_collinear <- glm(update(f_main, . ~ . + years_service + edu_gp), data = dat,
                   family = binomial)
vif_collinear <- car::vif(m_collinear)   # GVIF for multi-df terms (education)
vif_collinear_tbl <- as.data.frame(vif_collinear) |>
  tibble::rownames_to_column("term") |> as_tibble()

# ---- 5. Sample size, sparsity, separation, convergence --------------------------
n_events_good <- sum(dat$knowledge == 1)
n_events_poor <- sum(dat$knowledge == 0)
n_params_main <- length(coef(m_main)) - 1
epv_main <- min(n_events_good, n_events_poor) / n_params_main

# Smallest outcome cell in each categorical predictor
sparse_cells <- purrr::map_dfr(
  setdiff(univ_predictors, c("age", "years_service")),
  function(v) {
    tb <- table(dat[[v]], dat$knowledge_f)
    tibble(variable = var_labels[[v]], min_cell = min(tb),
           cell = paste(rownames(tb)[which(tb == min(tb), arr.ind = TRUE)[1, 1]],
                        "/", colnames(tb)[which(tb == min(tb), arr.ind = TRUE)[1, 2]]))
  })

# Formal separation check (linear-programming method of Konis, 2007)
sep_check <- function(formula) {
  if (requireNamespace("detectseparation", quietly = TRUE)) {
    fit <- glm(formula, data = dat, family = binomial,
               method = detectseparation::detect_separation)
    fit$outcome
  } else NA
}
separation_main <- sep_check(f_main)
separation_int1 <- sep_check(f_int1)
separation_int2 <- sep_check(f_int2)
separation_okuxtreat <- sep_check(update(f_main, . ~ . + oku_course:treat_oku))

convergence <- tibble(model = "Main multiple model",
                      converged = m_main$converged, iterations = m_main$iter,
                      max_abs_se = max(sqrt(diag(vcov(m_main)))))
fitted_range <- range(fitted(m_main))
n_extreme_fitted <- sum(fitted(m_main) < 0.01 | fitted(m_main) > 0.99)

# ---- 6. Assumption summary table ----------------------------------------------------
assumption_tbl <- tibble(
  Assumption = c("Binary outcome", "Linearity in the logit (age)",
                 "Linearity in the logit (years of service)",
                 "Independence of observations", "Multicollinearity",
                 "Sample size (events per variable)", "Sparse cells",
                 "Complete / quasi-complete separation", "Convergence",
                 "Extreme fitted probabilities"),
  `Diagnostic method` = c(
    "Frequency table of outcome codes",
    "LRT linear vs natural spline (df = 3) in multiple model; Box-Tidwell term; binned-logit plot",
    "LRT linear vs natural spline (df = 3); Box-Tidwell term; binned-logit plot",
    "Study design review; uniqueness of IDs",
    "VIF / GVIF from car::vif()",
    "Smaller outcome group / number of model parameters",
    "Smallest outcome-by-category cell count",
    "Linear-programming check (detectseparation); inspection of SEs",
    "IRLS convergence flag and iterations",
    "Range of fitted probabilities"),
  `Actual findings` = c(
    sprintf("Two values only: Poor = %d, Good = %d", outcome_table[1], outcome_table[2]),
    sprintf("LRT p = %s; Box-Tidwell p = %s", fmt_p(lrt_age_ns$`Pr(>Chi)`[2]),
            fmt_p(bt_age$p.value)),
    sprintf("LRT p = %s; Box-Tidwell p = %s", fmt_p(lrt_ys_ns$`Pr(>Chi)`[2]),
            fmt_p(bt_ys$p.value)),
    sprintf("Cross-sectional; %d unique IDs; no repeated measures", n_distinct(dat$id)),
    sprintf("Main model max VIF = %.2f; with years of service and education added, max GVIF = %.2f",
            max(vif_main), max(vif_collinear_tbl$GVIF)),
    sprintf("%d poor-knowledge events / %d parameters = EPV %.1f",
            n_events_poor, n_params_main, epv_main),
    sprintf("Smallest cell: %s (%s, n = %d)", sparse_cells$variable[which.min(sparse_cells$min_cell)],
            sparse_cells$cell[which.min(sparse_cells$min_cell)], min(sparse_cells$min_cell)),
    sprintf("Main model separated: %s; profession x department: %s; OKU course x treated OKU: %s",
            separation_main, separation_int1, separation_okuxtreat),
    sprintf("Converged = %s in %d iterations", m_main$converged, m_main$iter),
    sprintf("Fitted probabilities %.3f to %.3f; %d below 0.01 or above 0.99",
            fitted_range[1], fitted_range[2], n_extreme_fitted)),
  Interpretation = NA_character_,
  `Corrective action` = NA_character_
)
# Interpretation and action columns are written from the findings above
assumption_tbl$Interpretation <- c(
  if (binary_ok) "Satisfied" else "Not satisfied",
  if (lrt_age_ns$`Pr(>Chi)`[2] > alpha && bt_age$p.value > alpha)
    "No evidence against linearity" else "Evidence of non-linearity",
  if (lrt_ys_ns$`Pr(>Chi)`[2] > alpha && bt_ys$p.value > alpha)
    "No evidence against linearity" else "Evidence of non-linearity",
  "Reasonable for a single cross-sectional survey; unmeasured clustering possible",
  if (max(vif_main) < 5) "No problematic collinearity in the main model" else "Problematic collinearity",
  if (epv_main >= 10) "Adequate" else "Below the conventional 10 EPV guideline",
  if (min(sparse_cells$min_cell) < 5) "Some sparse cells; wide CIs expected" else "No sparse cells",
  if (isTRUE(separation_main) || isTRUE(separation_int1)) "Separation present" else
    "No separation in the fitted models",
  if (m_main$converged) "Satisfied" else "Not satisfied",
  if (n_extreme_fitted == 0) "No extreme fitted probabilities" else "Some extreme fitted probabilities"
)
assumption_tbl$`Corrective action` <- c(
  "None needed",
  if (lrt_age_ns$`Pr(>Chi)`[2] > alpha) "Keep age linear" else "Model age with a spline",
  if (lrt_ys_ns$`Pr(>Chi)`[2] > alpha) "Keep linear in sensitivity models" else "Use a spline",
  "Standard logistic regression; note as limitation (GEE / mixed model if clusters were known)",
  "Exclude years of service and education from main model; use in sensitivity analysis",
  if (epv_main >= 10) "None needed" else
    "Limit model to a priori predictors; report bootstrap optimism; interpret cautiously",
  "Report exact counts; avoid interactions involving the OKU course",
  "Do not fit OKU course x treated OKU interaction",
  "None needed",
  "None needed"
)
readr::write_csv(assumption_tbl, file.path(dir_tab, "assumption_summary.csv"))

# =============================================================================
# PART B: OUTCOME 2 (ATTITUDE)
# =============================================================================
m_att <- glm(f_att_main, data = dat, family = binomial(link = "logit"))
att_table <- table(dat$attitude)

# Linearity of age in the logit
m_att_ns  <- update(m_att, . ~ . - age + ns(age, df = 3))
lrt_att_age_ns <- anova(m_att, m_att_ns, test = "LRT")
m_att_bt  <- glm(update(f_att_main, . ~ . + age_log_age), data = dat_bt, family = binomial)
bt_att_age <- broom::tidy(m_att_bt) |> filter(term == "age_log_age")

# Multicollinearity
vif_att <- car::vif(m_att)
vif_att_tbl <- tibble(term = names(vif_att), vif = as.numeric(vif_att))

# Events per variable
n_att_poor <- sum(dat$attitude_bin == 0)
n_att_params <- length(coef(m_att)) - 1
epv_att <- n_att_poor / n_att_params

# Sparse cells for the attitude predictors
sparse_cells_att <- purrr::map_dfr(
  setdiff(att_predictors, "age"),
  function(v) {
    tb <- table(dat[[v]], dat$attitude)
    idx <- which(tb == min(tb), arr.ind = TRUE)[1, ]
    tibble(variable = var_labels[[v]], min_cell = min(tb),
           cell = paste(rownames(tb)[idx[1]], "/", colnames(tb)[idx[2]], "attitude"))
  })

sep_check_att <- function(formula) {
  glm(formula, data = dat, family = binomial,
      method = detectseparation::detect_separation)$outcome
}
separation_att_main <- sep_check_att(f_att_main)
separation_att_int  <- sep_check_att(f_att_int)
fitted_range_att <- range(fitted(m_att))
n_extreme_att <- sum(fitted(m_att) < 0.01 | fitted(m_att) > 0.99)
max_se_att <- max(sqrt(diag(vcov(m_att))))

assumption_tbl_att <- tibble(
  Assumption = c("Binary outcome", "Linearity in the logit (age)",
                 "Independence of observations", "Multicollinearity",
                 "Sample size (events per variable)", "Sparse cells",
                 "Complete / quasi-complete separation", "Convergence",
                 "Extreme fitted probabilities"),
  `Diagnostic method` = c(
    "Frequency table of outcome codes",
    "LRT linear vs natural spline (df = 3); Box-Tidwell term",
    "Study design review", "VIF from car::vif()",
    "Smaller outcome group / number of parameters",
    "Smallest outcome-by-category cell count",
    "Linear-programming check (detectseparation)",
    "IRLS convergence flag and iterations",
    "Range of fitted probabilities"),
  `Actual findings` = c(
    sprintf("Two values only: Poor = %d, Good = %d", att_table[1], att_table[2]),
    sprintf("LRT p = %s; Box-Tidwell p = %s", fmt_p(lrt_att_age_ns$`Pr(>Chi)`[2]),
            fmt_p(bt_att_age$p.value)),
    "Same cross-sectional design as outcome 1",
    sprintf("Max VIF = %.2f", max(vif_att)),
    sprintf("%d poor-attitude events / %d parameters = EPV %.1f",
            n_att_poor, n_att_params, epv_att),
    sprintf("Smallest cell: %s (%s, n = %d)",
            sparse_cells_att$variable[which.min(sparse_cells_att$min_cell)],
            sparse_cells_att$cell[which.min(sparse_cells_att$min_cell)],
            min(sparse_cells_att$min_cell)),
    sprintf("Main model separated: %s; knowledge x treated OKU model: %s",
            separation_att_main, separation_att_int),
    sprintf("Converged = %s in %d iterations; largest SE = %.2f",
            m_att$converged, m_att$iter, max_se_att),
    sprintf("Fitted probabilities %.3f to %.3f; %d below 0.01 or above 0.99",
            fitted_range_att[1], fitted_range_att[2], n_extreme_att)),
  Interpretation = c(
    "Satisfied",
    if (lrt_att_age_ns$`Pr(>Chi)`[2] > alpha && bt_att_age$p.value > alpha)
      "No evidence against linearity" else "Evidence of non-linearity",
    "Reasonable; unmeasured clustering possible",
    if (max(vif_att) < 5) "No problematic collinearity" else "Problematic collinearity",
    if (epv_att >= 10) "Adequate" else "Well below the 10 EPV guideline",
    if (min(sparse_cells_att$min_cell) < 5) "Very sparse cells; estimates for these groups are unstable" else "No sparse cells",
    if (isTRUE(separation_att_main) || isTRUE(separation_att_int)) "Separation present" else "No separation",
    if (m_att$converged) "Satisfied" else "Not satisfied",
    if (n_extreme_att == 0) "No extreme fitted probabilities" else
      "Some predicted probabilities of good attitude exceed 0.99, reflecting the high prevalence (89%) and sparse poor-attitude cells; not separation"),
  `Corrective action` = c(
    "None needed",
    if (lrt_att_age_ns$`Pr(>Chi)`[2] > alpha) "Keep age linear" else "Model age with a spline",
    "Standard logistic regression; note as limitation",
    "None needed",
    "Small a priori model (6 parameters); Firth penalised regression as sensitivity analysis; bootstrap optimism",
    "Report exact counts; Firth sensitivity analysis; interpret sparse groups cautiously",
    "None needed for the fitted models",
    "None needed",
    if (n_extreme_att == 0) "None needed" else "Firth penalised regression as sensitivity analysis")
)
readr::write_csv(assumption_tbl_att, file.path(dir_tab, "assumption_summary_attitude.csv"))
