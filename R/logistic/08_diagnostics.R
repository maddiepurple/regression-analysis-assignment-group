# =============================================================================
# 08_diagnostics.R
# PHASE 6 (ASSESS): influence diagnostics, sensitivity analysis, model fit,
# discrimination, calibration, internal validation and model comparison.
# =============================================================================

source(file.path("R", "logistic", "00_setup.R"))
dat <- readRDS(path_clean_rds)
if (!exists("univ_models")) source(file.path("R", "logistic", "05_univariable_logistic.R"))
if (!exists("m_int1")) source(file.path("R", "logistic", "07_interactions.R"))

m_main <- glm(f_main, data = dat, family = binomial(link = "logit"))
n <- nobs(m_main)
p <- length(coef(m_main))                 # parameters incl. intercept

# ---- A. Influence diagnostics -------------------------------------------------
diag_df <- dat |>
  mutate(
    obs        = row_number(),
    fitted     = fitted(m_main),
    leverage   = hatvalues(m_main),
    cooks_d    = cooks.distance(m_main),
    std_pearson = rstandard(m_main, type = "pearson"),
    std_dev    = rstandard(m_main, type = "deviance")
  )

# Conventional screening cut-offs (flags for inspection, not deletion rules)
cut_cook  <- 4 / n
cut_lev   <- 2 * p / n
cut_dfb   <- 2 / sqrt(n)
cut_resid <- 2

dfb <- as.data.frame(dfbetas(m_main))
names(dfb) <- paste0("dfb_", make.names(names(dfb)))
diag_df <- bind_cols(diag_df, dfb) |>
  mutate(
    flag_cook  = cooks_d > cut_cook,
    flag_lev   = leverage > cut_lev,
    flag_resid = abs(std_pearson) > cut_resid,
    n_dfb_flag = rowSums(abs(across(starts_with("dfb_"))) > cut_dfb),
    max_abs_dfb = apply(abs(across(starts_with("dfb_"))), 1, max)
  )

# DFBETAS: for each coefficient, how many observations exceed 2/sqrt(n), and
# the largest absolute value
dfb_summary <- diag_df |>
  select(starts_with("dfb_")) |>
  pivot_longer(everything(), names_to = "coefficient", values_to = "dfbeta") |>
  group_by(coefficient) |>
  summarise(n_exceed = sum(abs(dfbeta) > cut_dfb),
            max_abs = max(abs(dfbeta)),
            obs_max = which.max(abs(dfbeta)), .groups = "drop") |>
  mutate(coefficient = sub("^dfb_", "", coefficient)) |>
  arrange(desc(max_abs))

flagged <- diag_df |>
  filter(flag_cook) |>
  arrange(desc(cooks_d)) |>
  select(obs, id, knowledge_f, fitted, leverage, std_pearson, cooks_d,
         max_abs_dfb, age, gender, marital_gp, prof_gp, dept_group,
         adolescence_course, oku_course, treat_oku, family_oku)
readr::write_csv(flagged, file.path(dir_tab, "influential_observations.csv"))
readr::write_csv(dfb_summary, file.path(dir_tab, "dfbetas_summary.csv"))

infl_counts <- tibble(
  diagnostic = c("Cook's distance > 4/n", "Leverage > 2p/n",
                 "|Std. Pearson residual| > 2", "Any |DFBETAS| > 2/sqrt(n)",
                 "High leverage AND large residual"),
  cutoff = c(cut_cook, cut_lev, cut_resid, cut_dfb, NA),
  n_flagged = c(sum(diag_df$flag_cook), sum(diag_df$flag_lev),
                sum(diag_df$flag_resid), sum(diag_df$n_dfb_flag > 0),
                sum(diag_df$flag_lev & diag_df$flag_resid))
)

# ---- Plots --------------------------------------------------------------------------
label_top <- function(df, var, k = 5) df |> slice_max(.data[[var]], n = k)

fig_cook <- ggplot(diag_df, aes(obs, cooks_d)) +
  geom_segment(aes(xend = obs, yend = 0), colour = "grey60") +
  geom_point(aes(colour = flag_cook), size = 1.6) +
  geom_hline(yintercept = cut_cook, linetype = "dashed", colour = col_accent) +
  ggrepel::geom_text_repel(data = label_top(diag_df, "cooks_d"),
                           aes(label = paste0("ID ", id)), size = 3) +
  scale_colour_manual(values = c(`FALSE` = "grey40", `TRUE` = col_accent),
                      labels = c("Below 4/n", "Above 4/n"), name = NULL) +
  labs(title = "Cook's distance, multiple logistic regression model",
       subtitle = sprintf("Dashed line = 4/n = %.3f", cut_cook),
       x = "Observation (row number)", y = "Cook's distance")
save_fig(fig_cook, "fig15_cooks_distance", width = 9)

fig_lev <- ggplot(diag_df, aes(leverage, std_pearson)) +
  geom_hline(yintercept = c(-cut_resid, cut_resid), linetype = "dotted") +
  geom_vline(xintercept = cut_lev, linetype = "dashed", colour = col_accent) +
  geom_point(aes(size = cooks_d, colour = knowledge_f), alpha = 0.7) +
  ggrepel::geom_text_repel(data = label_top(diag_df, "cooks_d"),
                           aes(label = paste0("ID ", id)), size = 3) +
  scale_colour_manual(values = col_outcome, name = "Observed knowledge") +
  scale_size_continuous(name = "Cook's distance", range = c(0.8, 5)) +
  labs(title = "Leverage against standardised Pearson residual",
       subtitle = sprintf("Dashed line = 2p/n = %.3f; dotted lines = \u00b12", cut_lev),
       x = "Leverage (hat value)", y = "Standardised Pearson residual") +
  theme(legend.box = "vertical")
save_fig(fig_lev, "fig16_leverage_residuals", width = 9, height = 6)

fig_dfb <- diag_df |>
  select(obs, id, starts_with("dfb_")) |>
  select(-dfb_X.Intercept.) |>
  pivot_longer(starts_with("dfb_"), names_to = "coefficient", values_to = "dfbeta") |>
  mutate(coefficient = sub("^dfb_", "", coefficient)) |>
  ggplot(aes(obs, dfbeta)) +
  geom_hline(yintercept = c(-cut_dfb, cut_dfb), linetype = "dashed", colour = col_accent) +
  geom_point(aes(colour = abs(dfbeta) > cut_dfb), size = 0.9) +
  facet_wrap(~coefficient, ncol = 3) +
  scale_colour_manual(values = c(`FALSE` = "grey50", `TRUE` = col_accent), guide = "none") +
  labs(title = "DFBETAS for each coefficient of the multiple model",
       subtitle = sprintf("Dashed lines = \u00b12/\u221an = \u00b1%.3f", cut_dfb),
       x = "Observation (row number)", y = "DFBETAS")
save_fig(fig_dfb, "fig17_dfbetas", width = 10, height = 8)

# ---- Sensitivity analysis -------------------------------------------------------
# All flagged records were checked against the raw file: every value is within
# its valid range (see 02_import_clean.R), so none is a data error and none is
# deleted from the main analysis. Three refits show how much they matter.
# Wald CIs are used for this comparison: in the reduced data the OKU-course
# cells are very sparse, and profiling the likelihood there walks into
# near-separated regions (glm.fit warns "fitted probabilities 0 or 1").
tidy_or <- function(m, suffix) {
  ci <- confint.default(m)
  broom::tidy(m) |>
    transmute(term, or = exp(estimate), lo = exp(ci[term, 1]), hi = exp(ci[term, 2]),
              p = p.value) |>
    rename_with(~ paste0(.x, "_", suffix), -term)
}

# (S1) Remove ALL 18 Cook's-flagged observations at once.
dat_s1 <- dat |> filter(!(id %in% flagged$id))
m_s1 <- withCallingHandlers(
  glm(f_main, data = dat_s1, family = binomial),
  warning = function(w) {
    # Expected: removing every flagged poor-knowledge respondent who attended a
    # course leaves no poor-knowledge course attendees (checked just below).
    if (grepl("fitted probabilities numerically 0 or 1", conditionMessage(w)))
      invokeRestart("muffleWarning")
  })
s1_separation <- glm(f_main, data = dat_s1, family = binomial,
                     method = detectseparation::detect_separation)
s1_cells <- list(
  oku_course = table(dat_s1$oku_course, dat_s1$knowledge_f),
  adolescence_course = table(dat_s1$adolescence_course, dat_s1$knowledge_f)
)

# (S2) Remove only the most influential observations: Cook's D > 8/n
# (twice the screening cut-off).
cut_cook_strict <- 8 / n
ids_s2 <- diag_df$id[diag_df$cooks_d > cut_cook_strict]
dat_s2 <- dat |> filter(!(id %in% ids_s2))
s2_separation <- glm(f_main, data = dat_s2, family = binomial,
                     method = detectseparation::detect_separation)
m_s2 <- glm(f_main, data = dat_s2, family = binomial)

# (S3) Leave-one-out: drop each flagged observation in turn and record the
# range of every odds ratio across the 18 refits.
loo <- purrr::map_dfr(flagged$id, function(i) {
  m <- glm(f_main, data = dat |> filter(id != i), family = binomial)
  tibble(id = i, term = names(coef(m)), or = exp(coef(m)),
         p = summary(m)$coefficients[, 4])
})
loo_range <- loo |>
  group_by(term) |>
  summarise(loo_min = min(or), loo_max = max(or), loo_p_max = max(p),
            id_min = id[which.min(or)], id_max = id[which.max(or)], .groups = "drop")

sens_compare <- tidy_or(m_main, "full") |>
  left_join(tidy_or(m_s2, "s2"), by = "term") |>
  left_join(loo_range, by = "term") |>
  mutate(pct_change_s2 = 100 * (or_s2 - or_full) / or_full)
# Removing the strict-cut-off observations takes out all three poor-knowledge
# respondents who attended the OKU course, so that coefficient is not
# estimable in S2 (quasi-complete separation): blank it rather than report a
# meaningless number.
if (isTRUE(s2_separation$outcome)) {
  sep_terms <- names(which(is.infinite(s2_separation$coefficients)))
  sens_compare <- sens_compare |>
    mutate(across(c(or_s2, lo_s2, hi_s2, p_s2, pct_change_s2),
                  ~ if_else(term %in% sep_terms, NA_real_, .x)))
}
readr::write_csv(sens_compare, file.path(dir_tab, "sensitivity_influential.csv"))

# ---- B. Model fit, discrimination, calibration -----------------------------------
roc_main <- pROC::roc(dat$knowledge, fitted(m_main), quiet = TRUE, ci = TRUE)
roc_int1 <- pROC::roc(dat$knowledge, fitted(m_int1), quiet = TRUE, ci = TRUE)
roc_int2 <- pROC::roc(dat$knowledge, fitted(m_int2), quiet = TRUE, ci = TRUE)
roc_test_int1 <- pROC::roc.test(roc_main, roc_int1, method = "delong")

brier <- function(m) mean((m$y - fitted(m))^2)
brier_null <- mean((dat$knowledge - mean(dat$knowledge))^2)

hl_main <- performance::performance_hosmer(m_main, n_bins = 10)
r2_main <- list(mcfadden = mcfadden_r2(m_main),
                nagelkerke = as.numeric(performance::r2_nagelkerke(m_main)),
                tjur = as.numeric(performance::r2_tjur(m_main)))

fig_roc <- bind_rows(
  tibble(fpr = 1 - roc_main$specificities, tpr = roc_main$sensitivities,
         model = sprintf("Main effects (AUC %.3f)", pROC::auc(roc_main))),
  tibble(fpr = 1 - roc_int1$specificities, tpr = roc_int1$sensitivities,
         model = sprintf("+ Profession x Department (AUC %.3f)", pROC::auc(roc_int1)))
) |>
  ggplot(aes(fpr, tpr, colour = model)) +
  geom_abline(linetype = "dotted", colour = "grey50") +
  geom_path(linewidth = 0.8) +
  coord_equal() +
  scale_colour_manual(values = c(col_main, col_accent), name = NULL) +
  guides(colour = guide_legend(ncol = 1)) +
  labs(title = "ROC curves", x = "1 - specificity (false-positive rate)",
       y = "Sensitivity (true-positive rate)")
save_fig(fig_roc, "fig18_roc", width = 6.5, height = 6.5)

# Calibration: observed vs predicted in deciles of predicted risk + loess
calib_df <- diag_df |>
  mutate(decile = ntile(fitted, 10)) |>
  group_by(decile) |>
  summarise(pred = mean(fitted), obs = mean(knowledge), n = n(),
            se = sqrt(obs * (1 - obs) / n), .groups = "drop")
fig_calib <- ggplot() +
  geom_abline(linetype = "dashed", colour = "grey50") +
  geom_smooth(data = diag_df, aes(fitted, knowledge), method = "loess",
              formula = y ~ x, colour = col_main, fill = col_main, alpha = 0.15) +
  geom_pointrange(data = calib_df, aes(pred, obs, ymin = pmax(obs - 1.96 * se, 0),
                                       ymax = pmin(obs + 1.96 * se, 1)),
                  colour = col_accent) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1.05)) +
  labs(title = "Calibration of the main multiple model",
       subtitle = "Points = deciles of predicted probability (\u00b195% CI); line = loess",
       x = "Predicted probability of good knowledge",
       y = "Observed proportion with good knowledge")
save_fig(fig_calib, "fig19_calibration", width = 6.5, height = 6.5)

# ---- Internal validation: bootstrap optimism correction (rms) ---------------------
set.seed(seed)
lrm_main <- rms::lrm(f_main, data = dat, x = TRUE, y = TRUE)
val_main <- rms::validate(lrm_main, method = "boot", B = 500)
val_tbl <- tibble(
  index = rownames(val_main),
  apparent = val_main[, "index.orig"],
  optimism = val_main[, "optimism"],
  corrected = val_main[, "index.corrected"]
) |>
  filter(index %in% c("Dxy", "R2", "Slope", "B")) |>
  bind_rows(tibble(index = "AUC (from Dxy)",
                   apparent = (val_main["Dxy", "index.orig"] + 1) / 2,
                   optimism = val_main["Dxy", "optimism"] / 2,
                   corrected = (val_main["Dxy", "index.corrected"] + 1) / 2))
readr::write_csv(val_tbl, file.path(dir_tab, "bootstrap_validation.csv"))

# ---- C. Model comparison (Table 5) -------------------------------------------------
model_row <- function(m, name, preds, lrt = NA_character_) {
  r <- pROC::roc(m$y, fitted(m), quiet = TRUE)
  tibble(Model = name, Predictors = preds, n = nobs(m),
         Parameters = length(coef(m)), AIC = AIC(m),
         `McFadden R2` = mcfadden_r2(m), AUC = as.numeric(pROC::auc(r)),
         Brier = brier(m), `Interaction LRT` = lrt)
}
table5_df <- bind_rows(
  purrr::imap_dfr(univ_models, ~ model_row(.x, paste("Univariable:", var_labels[[.y]]),
                                          var_labels[[.y]])),
  model_row(m_main, "Multiple (main effects)", paste(unlist(var_labels[main_predictors]), collapse = ", ")),
  model_row(m_int1, "Interaction 1", "Main effects + Profession x Department",
            sprintf("\u03c7\u00b2(1) = %.2f, p = %s", lrt_int1$Deviance[2], fmt_p(lrt_int1$`Pr(>Chi)`[2]))),
  model_row(m_int2, "Interaction 2", "Main effects + Adolescence course x Treated OKU",
            sprintf("\u03c7\u00b2(1) = %.2f, p = %s", lrt_int2$Deviance[2], fmt_p(lrt_int2$`Pr(>Chi)`[2])))
)
readr::write_csv(table5_df, file.path(dir_tab, "table5_model_comparison.csv"))

table5 <- table5_df |>
  gt() |>
  fmt_number(c(AIC), decimals = 1) |>
  fmt_number(c(`McFadden R2`, AUC, Brier), decimals = 3) |>
  sub_missing(missing_text = "\u2014") |>
  cols_label(`McFadden R2` = "McFadden R\u00b2") |>
  tab_header(title = "Table 5. Logistic regression model comparison",
             subtitle = "All models fitted to the same 258 respondents") |>
  tab_source_note("AUC = area under the ROC curve (apparent, not optimism-corrected). Brier = mean squared error of predicted probabilities. Interaction LRT compares each interaction model with the main-effects model.")
save_gt(table5, "table5_model_comparison")

saveRDS(diag_df, file.path(dir_mod, "diagnostics_main.rds"))

# =============================================================================
# PART B: OUTCOME 2 (ATTITUDE)
# =============================================================================
if (!exists("m_att_int")) source(file.path("R", "logistic", "07_interactions.R"))
if (!exists("univ_att_models")) source(file.path("R", "logistic", "05_univariable_logistic.R"))
m_att <- glm(f_att_main, data = dat, family = binomial(link = "logit"))
p_att <- length(coef(m_att))
cut_lev_att <- 2 * p_att / n

dfb_att <- as.data.frame(dfbetas(m_att))
names(dfb_att) <- paste0("dfb_", make.names(names(dfb_att)))
diag_att <- dat |>
  mutate(obs = row_number(), fitted = fitted(m_att),
         leverage = hatvalues(m_att), cooks_d = cooks.distance(m_att),
         std_pearson = rstandard(m_att, type = "pearson")) |>
  bind_cols(dfb_att) |>
  mutate(flag_cook = cooks_d > cut_cook, flag_lev = leverage > cut_lev_att,
         flag_resid = abs(std_pearson) > cut_resid,
         n_dfb_flag = rowSums(abs(across(starts_with("dfb_"))) > cut_dfb),
         max_abs_dfb = apply(abs(across(starts_with("dfb_"))), 1, max))

infl_counts_att <- tibble(
  diagnostic = infl_counts$diagnostic,
  cutoff = c(cut_cook, cut_lev_att, cut_resid, cut_dfb, NA),
  n_flagged = c(sum(diag_att$flag_cook), sum(diag_att$flag_lev),
                sum(diag_att$flag_resid), sum(diag_att$n_dfb_flag > 0),
                sum(diag_att$flag_lev & diag_att$flag_resid))
)
dfb_summary_att <- diag_att |>
  select(starts_with("dfb_")) |>
  pivot_longer(everything(), names_to = "coefficient", values_to = "dfbeta") |>
  group_by(coefficient) |>
  summarise(n_exceed = sum(abs(dfbeta) > cut_dfb), max_abs = max(abs(dfbeta)),
            obs_max = which.max(abs(dfbeta)), .groups = "drop") |>
  mutate(coefficient = sub("^dfb_", "", coefficient)) |>
  arrange(desc(max_abs))
flagged_att <- diag_att |>
  filter(flag_cook) |> arrange(desc(cooks_d)) |>
  select(obs, id, attitude, fitted, leverage, std_pearson, cooks_d, max_abs_dfb,
         knowledge_f, age, gender, prof_gp, treat_oku, family_oku)
readr::write_csv(flagged_att, file.path(dir_tab, "influential_observations_attitude.csv"))

# Influence plots (same design as outcome 1, combined in one figure)
fig_infl_att <- (
  ggplot(diag_att, aes(obs, cooks_d)) +
    geom_segment(aes(xend = obs, yend = 0), colour = "grey60") +
    geom_point(aes(colour = flag_cook), size = 1.4) +
    geom_hline(yintercept = cut_cook, linetype = "dashed", colour = col_accent) +
    ggrepel::geom_text_repel(data = slice_max(diag_att, cooks_d, n = 5),
                             aes(label = paste0("ID ", id)), size = 3) +
    scale_colour_manual(values = c(`FALSE` = "grey40", `TRUE` = col_accent), guide = "none") +
    labs(title = "Cook's distance (attitude model)",
         subtitle = sprintf("Dashed line = 4/n = %.3f", cut_cook),
         x = "Observation (row number)", y = "Cook's distance")
) + (
  ggplot(diag_att, aes(leverage, std_pearson)) +
    geom_hline(yintercept = c(-cut_resid, cut_resid), linetype = "dotted") +
    geom_vline(xintercept = cut_lev_att, linetype = "dashed", colour = col_accent) +
    geom_point(aes(size = cooks_d, colour = attitude), alpha = 0.7) +
    scale_colour_manual(values = c(Poor = col_accent, Good = col_main), name = "Observed attitude") +
    scale_size_continuous(name = "Cook's distance", range = c(0.8, 5)) +
    labs(title = "Leverage vs standardised residual (attitude model)",
         subtitle = sprintf("Dashed line = 2p/n = %.3f", cut_lev_att),
         x = "Leverage (hat value)", y = "Standardised Pearson residual") +
    theme(legend.box = "vertical")
)
save_fig(fig_infl_att, "fig25_influence_attitude", width = 12, height = 5.5)

fig_dfb_att <- diag_att |>
  select(obs, starts_with("dfb_"), -dfb_X.Intercept.) |>
  pivot_longer(starts_with("dfb_"), names_to = "coefficient", values_to = "dfbeta") |>
  mutate(coefficient = sub("^dfb_", "", coefficient)) |>
  ggplot(aes(obs, dfbeta)) +
  geom_hline(yintercept = c(-cut_dfb, cut_dfb), linetype = "dashed", colour = col_accent) +
  geom_point(aes(colour = abs(dfbeta) > cut_dfb), size = 0.9) +
  facet_wrap(~coefficient, ncol = 3) +
  scale_colour_manual(values = c(`FALSE` = "grey50", `TRUE` = col_accent), guide = "none") +
  labs(title = "DFBETAS for each coefficient of the attitude model",
       subtitle = sprintf("Dashed lines = \u00b12/\u221an = \u00b1%.3f", cut_dfb),
       x = "Observation (row number)", y = "DFBETAS")
save_fig(fig_dfb_att, "fig26_dfbetas_attitude", width = 10, height = 6)

# Sensitivity: leave-one-out over the Cook's-flagged respondents
loo_att <- purrr::map_dfr(flagged_att$id, function(i) {
  m <- glm(f_att_main, data = dat |> filter(id != i), family = binomial)
  tibble(id = i, term = names(coef(m)), or = exp(coef(m)),
         p = summary(m)$coefficients[, 4])
})
sens_att <- tidy_or_glm(m_att, profile = FALSE) |>
  select(term, or_full = or, lo_full = or_low, hi_full = or_high, p_full = p.value) |>
  left_join(loo_att |> group_by(term) |>
              summarise(loo_min = min(or), loo_max = max(or),
                        n_sig = sum(p < alpha), n_refit = n(),
                        p_max = max(p), id_pmax = id[which.max(p)], .groups = "drop"),
            by = "term")
readr::write_csv(sens_att, file.path(dir_tab, "sensitivity_influential_attitude.csv"))

# Fit, discrimination, calibration
roc_att <- pROC::roc(dat$attitude_bin, fitted(m_att), quiet = TRUE, ci = TRUE)
roc_att_int <- pROC::roc(dat$attitude_bin, fitted(m_att_int), quiet = TRUE, ci = TRUE)
brier_null_att <- mean((dat$attitude_bin - mean(dat$attitude_bin))^2)
hl_att <- performance::performance_hosmer(m_att, n_bins = 10)
r2_att <- list(mcfadden = mcfadden_r2(m_att),
               nagelkerke = as.numeric(performance::r2_nagelkerke(m_att)),
               tjur = as.numeric(performance::r2_tjur(m_att)))

calib_att <- diag_att |>
  mutate(decile = ntile(fitted, 5)) |>
  group_by(decile) |>
  summarise(pred = mean(fitted), obs = mean(attitude_bin), n = n(),
            se = sqrt(obs * (1 - obs) / n), .groups = "drop")
fig_perf_att <- (
  tibble(fpr = 1 - roc_att$specificities, tpr = roc_att$sensitivities) |>
    ggplot(aes(fpr, tpr)) +
    geom_abline(linetype = "dotted", colour = "grey50") +
    geom_path(colour = col_main, linewidth = 0.8) +
    coord_equal() +
    labs(title = sprintf("ROC curve, attitude model (AUC %.3f)", pROC::auc(roc_att)),
         x = "1 - specificity", y = "Sensitivity")
) + (
  ggplot() +
    geom_abline(linetype = "dashed", colour = "grey50") +
    geom_smooth(data = diag_att, aes(fitted, attitude_bin), method = "loess",
                formula = y ~ x, colour = col_main, fill = col_main, alpha = 0.15) +
    geom_pointrange(data = calib_att, aes(pred, obs, ymin = pmax(obs - 1.96 * se, 0),
                                          ymax = pmin(obs + 1.96 * se, 1)),
                    colour = col_accent) +
    coord_equal(xlim = c(0.4, 1), ylim = c(0.4, 1.05)) +
    labs(title = "Calibration, attitude model",
         subtitle = "Points = quintiles of predicted probability (\u00b195% CI)",
         x = "Predicted probability of good attitude", y = "Observed proportion")
)
save_fig(fig_perf_att, "fig27_roc_calibration_attitude", width = 11, height = 5.5)

set.seed(seed)
lrm_att <- rms::lrm(f_att_main, data = dat, x = TRUE, y = TRUE)
val_att <- rms::validate(lrm_att, method = "boot", B = 500)
val_tbl_att <- tibble(index = rownames(val_att), apparent = val_att[, "index.orig"],
                      optimism = val_att[, "optimism"], corrected = val_att[, "index.corrected"]) |>
  filter(index %in% c("Dxy", "R2", "Slope", "B")) |>
  bind_rows(tibble(index = "AUC (from Dxy)",
                   apparent = (val_att["Dxy", "index.orig"] + 1) / 2,
                   optimism = val_att["Dxy", "optimism"] / 2,
                   corrected = (val_att["Dxy", "index.corrected"] + 1) / 2))
readr::write_csv(val_tbl_att, file.path(dir_tab, "bootstrap_validation_attitude.csv"))

# Table 5b: model comparison for attitude
table5_att_df <- bind_rows(
  purrr::imap_dfr(univ_att_models, ~ model_row(.x, paste("Univariable:", var_labels[[.y]]),
                                              var_labels[[.y]])),
  model_row(m_att, "Multiple (main effects)", paste(unlist(var_labels[att_predictors]), collapse = ", ")),
  model_row(m_att_int, "Interaction", "Main effects + Knowledge x Treated OKU",
            sprintf("\u03c7\u00b2(1) = %.2f, p = %s", lrt_att_int$Deviance[2],
                    fmt_p(lrt_att_int$`Pr(>Chi)`[2])))
)
readr::write_csv(table5_att_df, file.path(dir_tab, "table5b_model_comparison_attitude.csv"))
table5_att <- table5_att_df |>
  gt() |>
  fmt_number(AIC, decimals = 1) |>
  fmt_number(c(`McFadden R2`, AUC, Brier), decimals = 3) |>
  sub_missing(missing_text = "\u2014") |>
  cols_label(`McFadden R2` = "McFadden R\u00b2") |>
  tab_header(title = "Table 5b. Model comparison, attitude outcome",
             subtitle = "All models fitted to the same 258 respondents") |>
  tab_source_note("AUC is apparent (not optimism-corrected). Interaction LRT compares the interaction model with the main-effects model.")
save_gt(table5_att, "table5b_model_comparison_attitude")
saveRDS(diag_att, file.path(dir_mod, "diagnostics_attitude.rds"))
