# =============================================================================
# 07_interactions.R
# PHASE 5C (APPLY): effect modification.
#   Primary   : profession x department  (does the doctor / non-doctor
#               difference in knowledge depend on surgical vs non-surgical work?)
#   Secondary : adolescence course x treated OKU patients (does training matter
#               more for staff who have hands-on experience?)
# The OKU course x treated OKU interaction was NOT fitted: it has an empty cell
# and shows quasi-complete separation (see 04_assumptions.R).
# =============================================================================

source(file.path("R", "logistic", "00_setup.R"))
dat <- readRDS(path_clean_rds)

m_main <- glm(f_main, data = dat, family = binomial(link = "logit"))
m_int1 <- glm(f_int1, data = dat, family = binomial(link = "logit"))
m_int2 <- glm(f_int2, data = dat, family = binomial(link = "logit"))
# All three models use the same 258 complete observations, so the
# likelihood-ratio tests compare properly nested models.
stopifnot(nobs(m_main) == nobs(m_int1), nobs(m_main) == nobs(m_int2))

# Cell counts behind each interaction
cells_int1 <- dat |> count(prof_gp, dept_group, knowledge_f) |>
  pivot_wider(names_from = knowledge_f, values_from = n, values_fill = 0)
cells_int2 <- dat |> count(adolescence_course, treat_oku, knowledge_f) |>
  pivot_wider(names_from = knowledge_f, values_from = n, values_fill = 0)

tidy_int <- function(m) {
  ci <- suppressMessages(confint(m, level = conf_level))
  broom::tidy(m) |>
    mutate(conf.low = ci[term, 1], conf.high = ci[term, 2],
           or = exp(estimate), or_low = exp(conf.low), or_high = exp(conf.high))
}
tidy_int1 <- tidy_int(m_int1)
tidy_int2 <- tidy_int(m_int2)

lrt_int1 <- anova(m_main, m_int1, test = "LRT")
lrt_int2 <- anova(m_main, m_int2, test = "LRT")

int_compare <- tibble(
  model = c("Main effects", "+ Profession x Department",
            "+ Adolescence course x Treated OKU"),
  n = c(nobs(m_main), nobs(m_int1), nobs(m_int2)),
  df = c(length(coef(m_main)), length(coef(m_int1)), length(coef(m_int2))),
  deviance = c(deviance(m_main), deviance(m_int1), deviance(m_int2)),
  AIC = c(AIC(m_main), AIC(m_int1), AIC(m_int2)),
  BIC = c(BIC(m_main), BIC(m_int1), BIC(m_int2)),
  mcfadden = c(mcfadden_r2(m_main), mcfadden_r2(m_int1), mcfadden_r2(m_int2)),
  lrt_chisq = c(NA, lrt_int1$Deviance[2], lrt_int2$Deviance[2]),
  lrt_p = c(NA, lrt_int1$`Pr(>Chi)`[2], lrt_int2$`Pr(>Chi)`[2])
)
readr::write_csv(int_compare, file.path(dir_tab, "interaction_model_comparison.csv"))

# ---- Conditional (stratum-specific) odds ratios --------------------------------
# In m_int1, the prof_gpDoctor coefficient is the doctor effect in the
# REFERENCE department (surgical) only. The effect in non-surgical departments
# is prof_gpDoctor + prof_gpDoctor:dept_groupNon-surgical.
k1 <- "prof_gpDoctor:dept_groupNon-surgical"
cond_int1 <- bind_rows(
  lincom_or(m_int1, c(prof_gpDoctor = 1), "Doctor vs non-doctor | Surgical"),
  lincom_or(m_int1, setNames(c(1, 1), c("prof_gpDoctor", k1)),
            "Doctor vs non-doctor | Non-surgical"),
  lincom_or(m_int1, c(`dept_groupNon-surgical` = 1),
            "Non-surgical vs surgical | Non-doctor"),
  lincom_or(m_int1, setNames(c(1, 1), c("dept_groupNon-surgical", k1)),
            "Non-surgical vs surgical | Doctor"),
  lincom_or(m_int1, setNames(1, k1), "Ratio of ORs (interaction term)")
)
k2 <- "adolescence_courseYes:treat_okuYes"
cond_int2 <- bind_rows(
  lincom_or(m_int2, c(adolescence_courseYes = 1),
            "Adolescence course yes vs no | Never treated OKU"),
  lincom_or(m_int2, setNames(c(1, 1), c("adolescence_courseYes", k2)),
            "Adolescence course yes vs no | Treated OKU"),
  lincom_or(m_int2, setNames(1, k2), "Ratio of ORs (interaction term)")
)
readr::write_csv(bind_rows(cond_int1, cond_int2),
                 file.path(dir_tab, "interaction_conditional_ors.csv"))

# ---- Predicted probabilities ----------------------------------------------------
# ggeffects::predict_response() with margin = "empirical": predictions are
# averaged over the observed distribution of the other predictors
# (marginal standardisation), so they describe the study population rather
# than one reference profile.
pred_int1 <- ggeffects::predict_response(m_int1, terms = c("dept_group", "prof_gp"),
                                          margin = "empirical")
pred_int2 <- ggeffects::predict_response(m_int2, terms = c("treat_oku", "adolescence_course"),
                                          margin = "empirical")
pred_main1 <- ggeffects::predict_response(m_main, terms = c("dept_group", "prof_gp"),
                                          margin = "empirical")

int_plot <- function(pred, title, xlab, leglab) {
  as.data.frame(pred) |>
    ggplot(aes(x, predicted, colour = group, group = group)) +
    geom_line(position = position_dodge(0.25), linewidth = 0.8) +
    geom_pointrange(aes(ymin = conf.low, ymax = conf.high),
                    position = position_dodge(0.25)) +
    scale_y_continuous(labels = percent, limits = c(0, 1)) +
    scale_colour_manual(values = c(col_accent, col_main), name = leglab) +
    labs(title = title,
         subtitle = "Average predicted probability, 95% CI",
         x = xlab, y = "Predicted probability of good knowledge")
}
fig_int1 <- int_plot(pred_int1, "Profession x department interaction",
                     "Department", "Profession")
fig_int1_main <- int_plot(pred_main1, "Main-effects model (no interaction)",
                          "Department", "Profession")
fig_int2 <- int_plot(pred_int2, "Adolescence course x treated OKU interaction",
                     "Has treated OKU patients", "Attended adolescence course")
save_fig(fig_int1_main + fig_int1 + plot_layout(guides = "collect") +
           plot_annotation(caption = "Predictions averaged over the observed values of the other predictors (marginal standardisation).") &
           theme(legend.position = "bottom"),
         "fig12_interaction_prof_dept", width = 11, height = 5)
save_fig(fig_int2, "fig13_interaction_course_treat", width = 7, height = 5)

# ---- Continuous predictor in an interaction: predicted probability by age ------
pred_age_prof <- ggeffects::predict_response(m_int1, terms = c("age [27:59]", "prof_gp", "dept_group"),
                                             margin = "empirical")
fig_int_age <- as.data.frame(pred_age_prof) |>
  ggplot(aes(x, predicted, colour = group, fill = group)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~facet) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  scale_colour_manual(values = c(col_accent, col_main), name = "Profession") +
  scale_fill_manual(values = c(col_accent, col_main), name = "Profession") +
  labs(title = "Predicted probability of good knowledge across age",
       subtitle = "Profession x department model; averaged over other predictors",
       x = "Age (years)", y = "Predicted probability of good knowledge")
save_fig(fig_int_age, "fig14_interaction_age_profiles", width = 10, height = 4.8)

saveRDS(list(m_int1 = m_int1, m_int2 = m_int2), file.path(dir_mod, "interaction_models.rds"))

# =============================================================================
# PART B: OUTCOME 2 (ATTITUDE) - knowledge x treated OKU patients
# =============================================================================
m_att <- glm(f_att_main, data = dat, family = binomial(link = "logit"))
m_att_int <- glm(f_att_int, data = dat, family = binomial(link = "logit"))
stopifnot(nobs(m_att) == nobs(m_att_int))

cells_att_int <- dat |> count(knowledge_f, treat_oku, attitude) |>
  pivot_wider(names_from = attitude, values_from = n, values_fill = 0)
tidy_att_int <- tidy_or_glm(m_att_int)
lrt_att_int <- anova(m_att, m_att_int, test = "LRT")

k_att <- "knowledge_fGood:treat_okuYes"
cond_att_int <- bind_rows(
  lincom_or(m_att_int, c(knowledge_fGood = 1), "Good vs poor knowledge | Never treated OKU"),
  lincom_or(m_att_int, setNames(c(1, 1), c("knowledge_fGood", k_att)),
            "Good vs poor knowledge | Treated OKU"),
  lincom_or(m_att_int, setNames(1, k_att), "Ratio of ORs (interaction term)")
)
att_int_compare <- tibble(
  model = c("Main effects", "+ Knowledge x Treated OKU"),
  n = c(nobs(m_att), nobs(m_att_int)),
  df = c(length(coef(m_att)), length(coef(m_att_int))),
  deviance = c(deviance(m_att), deviance(m_att_int)),
  AIC = c(AIC(m_att), AIC(m_att_int)), BIC = c(BIC(m_att), BIC(m_att_int)),
  mcfadden = c(mcfadden_r2(m_att), mcfadden_r2(m_att_int)),
  lrt_chisq = c(NA, lrt_att_int$Deviance[2]), lrt_p = c(NA, lrt_att_int$`Pr(>Chi)`[2])
)
readr::write_csv(att_int_compare, file.path(dir_tab, "interaction_model_comparison_attitude.csv"))

pred_att_int  <- ggeffects::predict_response(m_att_int, terms = c("treat_oku", "knowledge_f"),
                                             margin = "empirical")
pred_att_main <- ggeffects::predict_response(m_att, terms = c("treat_oku", "knowledge_f"),
                                             margin = "empirical")
fig_att_int <- (int_plot(pred_att_main, "Main-effects model (no interaction)",
                         "Has treated OKU patients", "Knowledge") +
                  labs(y = "Predicted probability of good attitude") +
                int_plot(pred_att_int, "Knowledge x treated OKU interaction",
                         "Has treated OKU patients", "Knowledge") +
                  labs(y = "Predicted probability of good attitude")) +
  plot_layout(guides = "collect") +
  plot_annotation(caption = "Predictions averaged over the observed values of the other predictors (marginal standardisation).") &
  theme(legend.position = "bottom")
save_fig(fig_att_int, "fig24_interaction_attitude", width = 11, height = 5)
saveRDS(m_att_int, file.path(dir_mod, "interaction_model_attitude.rds"))
