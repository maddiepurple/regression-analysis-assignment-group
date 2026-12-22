# =============================================================================
# 05_univariable_logistic.R
# PHASE 5A (APPLY): one logistic regression per explanatory variable.
# Confidence intervals: profile-likelihood 95% CIs (confint.glm, R >= 4.4).
# =============================================================================

source(file.path("R", "logistic", "00_setup.R"))
dat <- readRDS(path_clean_rds)

fit_univ <- function(v) {
  glm(reformulate(v, response = "knowledge"), data = dat,
      family = binomial(link = "logit"))
}
univ_models <- purrr::set_names(univ_predictors) |> purrr::map(fit_univ)

# Tidy each model: coefficient, SE, z statistic, p, CI on both scales.
tidy_univ <- purrr::imap_dfr(univ_models, function(m, v) {
  ci <- suppressMessages(confint(m, level = conf_level))   # profile likelihood
  broom::tidy(m) |>
    filter(term != "(Intercept)") |>
    mutate(
      variable  = v,
      label     = var_labels[[v]],
      level     = if (is.factor(dat[[v]])) sub(paste0("^", v), "", term) else "per 1-year increase",
      reference = if (is.factor(dat[[v]])) levels(dat[[v]])[1] else NA_character_,
      conf.low  = ci[term, 1], conf.high = ci[term, 2],
      or        = exp(estimate), or_low = exp(conf.low), or_high = exp(conf.high),
      n         = nobs(m), aic = AIC(m), mcfadden = mcfadden_r2(m),
      lrt_p     = anova(m, test = "LRT")$`Pr(>Chi)`[2]   # overall test per variable
    )
})
readr::write_csv(tidy_univ, file.path(dir_tab, "table3_univariable.csv"))

# ---- Table 3 (gt) ------------------------------------------------------------
table3 <- tidy_univ |>
  mutate(Predictor = ifelse(is.na(reference), label,
                            paste0(label, ": ", level, " vs ", reference)),
         `95% CI (OR)` = sprintf("%.2f to %.2f", or_low, or_high),
         `P-value` = fmt_p(p.value)) |>
  select(Predictor, Coefficient = estimate, `Std. error` = std.error,
         `z` = statistic, `Crude OR` = or, `95% CI (OR)`, `P-value`) |>
  gt() |>
  fmt_number(c(Coefficient, `Std. error`, z, `Crude OR`), decimals = 3) |>
  tab_header(title = "Table 3. Univariable logistic regression of good knowledge",
             subtitle = "Each row is a separate model; n = 258 for every model") |>
  tab_source_note("OR = odds ratio of good (vs poor) knowledge. 95% CIs are profile-likelihood intervals; p-values are Wald z-tests.")
save_gt(table3, "table3_univariable")

# Same results as a gtsummary table (used in the report next to Table 4)
table3_gts <- dat |>
  select(knowledge, all_of(univ_predictors)) |>
  tbl_uvregression(method = glm, y = knowledge,
                   method.args = list(family = binomial),
                   exponentiate = TRUE, hide_n = TRUE) |>
  add_global_p() |>
  bold_labels()

# ---- Forest plot of crude ORs ------------------------------------------------
fig_univ_forest <- tidy_univ |>
  mutate(Predictor = ifelse(is.na(reference), label,
                            paste0(label, ": ", level)),
         Predictor = fct_rev(fct_inorder(Predictor))) |>
  ggplot(aes(or, Predictor)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(xmin = or_low, xmax = or_high), width = 0.2, orientation = "y", colour = col_main) +
  geom_point(size = 2.5, colour = col_main) +
  scale_x_log10() +
  labs(title = "Crude odds ratios for good knowledge",
       subtitle = "Univariable logistic regression, 95% profile-likelihood CI",
       x = "Crude odds ratio (log scale)", y = NULL)
save_fig(fig_univ_forest, "fig10_forest_univariable", width = 8, height = 5.5)

saveRDS(univ_models, file.path(dir_mod, "univariable_models.rds"))

# =============================================================================
# PART B: OUTCOME 2 (ATTITUDE) - knowledge is one of the predictors
# =============================================================================
univ_att <- run_univariable(dat, "attitude_bin", att_univ_predictors)
univ_att_models <- univ_att$models
tidy_univ_att <- univ_att$tidy
readr::write_csv(tidy_univ_att, file.path(dir_tab, "table3b_univariable_attitude.csv"))

table3_att <- or_gt(tidy_univ_att, dat, att_univ_predictors, "Crude OR") |>
  tab_header(title = "Table 3b. Univariable logistic regression of good attitude",
             subtitle = "Each row is a separate model; n = 258 for every model") |>
  tab_source_note("OR = odds ratio of good (vs poor) attitude. 95% profile-likelihood CIs; Wald z-test p-values.")
save_gt(table3_att, "table3b_univariable_attitude")

fig_univ_forest_att <- tidy_univ_att |>
  mutate(Predictor = term_label_generic(term, dat, att_univ_predictors),
         Predictor = fct_rev(fct_inorder(Predictor))) |>
  ggplot(aes(or, Predictor)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(xmin = or_low, xmax = or_high), width = 0.2,
                orientation = "y", colour = col_main) +
  geom_point(size = 2.5, colour = col_main) +
  scale_x_log10() +
  labs(title = "Crude odds ratios for good attitude",
       subtitle = "Univariable logistic regression, 95% profile-likelihood CI",
       x = "Crude odds ratio (log scale)", y = NULL)
save_fig(fig_univ_forest_att, "fig22_forest_univariable_attitude", width = 8, height = 5.5)
saveRDS(univ_att_models, file.path(dir_mod, "univariable_models_attitude.rds"))
