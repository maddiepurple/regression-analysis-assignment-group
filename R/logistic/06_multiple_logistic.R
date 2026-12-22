# =============================================================================
# 06_multiple_logistic.R
# PHASE 5B (APPLY): multiple logistic regression with a priori predictors.
# =============================================================================

source(file.path("R", "logistic", "00_setup.R"))
dat <- readRDS(path_clean_rds)
if (!exists("tidy_univ")) source(file.path("R", "logistic", "05_univariable_logistic.R"))

m_main <- glm(f_main, data = dat, family = binomial(link = "logit"))

ci_main <- suppressMessages(confint(m_main, level = conf_level))
tidy_main <- broom::tidy(m_main) |>
  mutate(conf.low = ci_main[term, 1], conf.high = ci_main[term, 2],
         or = exp(estimate), or_low = exp(conf.low), or_high = exp(conf.high))

# Type II likelihood-ratio tests for each predictor (adjusted for the others)
lrt_main <- car::Anova(m_main, type = 2, test.statistic = "LR") |>
  as.data.frame() |> tibble::rownames_to_column("variable") |> as_tibble()

readr::write_csv(tidy_main, file.path(dir_tab, "table4_multiple.csv"))

# ---- Table 4 (gt) --------------------------------------------------------------
term_label <- function(term) {
  purrr::map_chr(term, function(t) {
    if (t == "(Intercept)") return("Intercept")
    v <- main_predictors[startsWith(t, main_predictors)][1]
    if (!is.factor(dat[[v]])) return(paste0(var_labels[[v]], " (per year)"))
    paste0(var_labels[[v]], ": ", sub(paste0("^", v), "", t), " vs ",
           levels(dat[[v]])[1])
  })
}
table4 <- tidy_main |>
  mutate(Predictor = term_label(term),
         `95% CI (OR)` = sprintf("%.2f to %.2f", or_low, or_high),
         `Adjusted OR` = ifelse(term == "(Intercept)", NA, or),
         `95% CI (OR)` = ifelse(term == "(Intercept)", "", `95% CI (OR)`),
         `P-value` = fmt_p(p.value)) |>
  select(Predictor, Coefficient = estimate, `Std. error` = std.error,
         `Adjusted OR`, `95% CI (OR)`, `P-value`) |>
  gt() |>
  fmt_number(c(Coefficient, `Std. error`, `Adjusted OR`), decimals = 3) |>
  sub_missing(missing_text = "") |>
  tab_header(title = "Table 4. Multiple logistic regression of good knowledge",
             subtitle = sprintf("n = %d; AIC = %.1f; McFadden pseudo-R\u00b2 = %.3f",
                                nobs(m_main), AIC(m_main), mcfadden_r2(m_main))) |>
  tab_source_note("Adjusted OR = odds ratio of good knowledge holding the other predictors constant. 95% profile-likelihood CIs; Wald z-test p-values.")
save_gt(table4, "table4_multiple")

table4_gts <- tbl_regression(m_main, exponentiate = TRUE,
                             label = var_labels[main_predictors]) |>
  add_global_p() |> bold_labels()

# ---- Crude vs adjusted comparison ---------------------------------------------------
crude_adj <- tidy_univ |>
  filter(variable %in% main_predictors) |>
  select(term, label, crude_or = or, crude_low = or_low, crude_high = or_high,
         crude_beta = estimate) |>
  inner_join(tidy_main |> select(term, adj_or = or, adj_low = or_low,
                                 adj_high = or_high, adj_beta = estimate),
             by = "term") |>
  mutate(Predictor = term_label(term),
         # Change-in-estimate on the log-odds scale (a 10% change in the OR is
         # a common, heuristic flag for confounding)
         pct_change_or = 100 * (adj_or - crude_or) / crude_or)
readr::write_csv(crude_adj, file.path(dir_tab, "crude_vs_adjusted.csv"))

fig_crude_adj <- crude_adj |>
  select(Predictor, crude_or, crude_low, crude_high, adj_or, adj_low, adj_high) |>
  pivot_longer(-Predictor, names_to = c("type", ".value"),
               names_pattern = "(crude|adj)_(.*)") |>
  mutate(type = if_else(type == "crude", "Crude", "Adjusted"),
         Predictor = fct_rev(fct_inorder(Predictor))) |>
  ggplot(aes(or, Predictor, colour = type)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.25, orientation = "y",
                 position = position_dodge(0.6)) +
  geom_point(size = 2.3, position = position_dodge(0.6)) +
  scale_x_log10() +
  scale_colour_manual(values = c(Crude = "grey55", Adjusted = col_main), name = NULL) +
  labs(title = "Crude and adjusted odds ratios for good knowledge",
       subtitle = "95% profile-likelihood confidence intervals",
       x = "Odds ratio (log scale)", y = NULL)
save_fig(fig_crude_adj, "fig11_forest_crude_vs_adjusted", width = 9, height = 5.5)

# ---- Sensitivity specifications ----------------------------------------------------
# (a) years of service instead of age; (b) education instead of profession
m_sens_service <- update(m_main, . ~ . - age + years_service)
m_sens_edu     <- update(m_main, . ~ . - prof_gp + edu_gp)

saveRDS(m_main, file.path(dir_mod, "model_main.rds"))

# =============================================================================
# PART B: OUTCOME 2 (ATTITUDE)
# =============================================================================
m_att <- glm(f_att_main, data = dat, family = binomial(link = "logit"))
tidy_att <- tidy_or_glm(m_att)
lrt_att <- car::Anova(m_att, type = 2, test.statistic = "LR") |>
  as.data.frame() |> tibble::rownames_to_column("variable") |> as_tibble()
readr::write_csv(tidy_att, file.path(dir_tab, "table4b_multiple_attitude.csv"))

table4_att <- or_gt(tidy_att, dat, att_predictors, "Adjusted OR", drop_intercept = FALSE) |>
  tab_header(title = "Table 4b. Multiple logistic regression of good attitude",
             subtitle = sprintf("n = %d; AIC = %.1f; McFadden pseudo-R\u00b2 = %.3f",
                                nobs(m_att), AIC(m_att), mcfadden_r2(m_att))) |>
  tab_source_note("Adjusted OR = odds ratio of good attitude holding the other predictors constant. 95% profile-likelihood CIs; Wald z-test p-values.")
save_gt(table4_att, "table4b_multiple_attitude")

# Crude vs adjusted
crude_adj_att <- tidy_univ_att |>
  filter(variable %in% att_predictors) |>
  select(term, crude_or = or, crude_low = or_low, crude_high = or_high) |>
  inner_join(tidy_att |> select(term, adj_or = or, adj_low = or_low, adj_high = or_high),
             by = "term") |>
  mutate(Predictor = term_label_generic(term, dat, att_predictors),
         pct_change_or = 100 * (adj_or - crude_or) / crude_or)
readr::write_csv(crude_adj_att, file.path(dir_tab, "crude_vs_adjusted_attitude.csv"))

fig_crude_adj_att <- crude_adj_att |>
  select(Predictor, crude_or, crude_low, crude_high, adj_or, adj_low, adj_high) |>
  pivot_longer(-Predictor, names_to = c("type", ".value"),
               names_pattern = "(crude|adj)_(.*)") |>
  mutate(type = if_else(type == "crude", "Crude", "Adjusted"),
         Predictor = fct_rev(fct_inorder(Predictor))) |>
  ggplot(aes(or, Predictor, colour = type)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.25, orientation = "y",
                position = position_dodge(0.6)) +
  geom_point(size = 2.3, position = position_dodge(0.6)) +
  scale_x_log10() +
  scale_colour_manual(values = c(Crude = "grey55", Adjusted = col_main), name = NULL) +
  labs(title = "Crude and adjusted odds ratios for good attitude",
       subtitle = "95% profile-likelihood confidence intervals",
       x = "Odds ratio (log scale)", y = NULL)
save_fig(fig_crude_adj_att, "fig23_forest_crude_vs_adjusted_attitude", width = 9, height = 5)

# Sensitivity: Firth bias-reduced logistic regression (brglm2), recommended
# when events per variable are low and some cells are sparse (Firth, 1993).
m_att_firth <- glm(f_att_main, data = dat, family = binomial,
                   method = brglm2::brglmFit, type = "AS_mean")
# broom warns once that brglmFit objects are tidied with its glm method;
# checked: estimates and SEs match coef() and vcov() of the Firth fit.
tidy_att_firth <- suppressWarnings(tidy_or_glm(m_att_firth, profile = FALSE))
firth_compare <- tidy_att |>
  select(term, or_ml = or, lo_ml = or_low, hi_ml = or_high, p_ml = p.value) |>
  left_join(tidy_att_firth |> select(term, or_firth = or, lo_firth = or_low,
                                     hi_firth = or_high, p_firth = p.value),
            by = "term")
readr::write_csv(firth_compare, file.path(dir_tab, "attitude_ml_vs_firth.csv"))

saveRDS(m_att, file.path(dir_mod, "model_main_attitude.rds"))
