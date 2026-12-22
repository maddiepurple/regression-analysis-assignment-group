# =============================================================================
# 09_tables_figures.R
# PHASE 7 (PRESENT): build the remaining publication tables, write an index of
# every table and figure, and record the R session for reproducibility.
# =============================================================================

source(file.path("R", "logistic", "00_setup.R"))
if (!exists("assumption_tbl")) source(file.path("R", "logistic", "04_assumptions.R"))
if (!exists("table5_df"))      source(file.path("R", "logistic", "08_diagnostics.R"))
if (!exists("firth_compare"))  source(file.path("R", "logistic", "06_multiple_logistic.R"))

# Assumption-checking summary table
assumption_gt <- assumption_tbl |>
  gt() |>
  tab_header(title = "Assumption-checking summary, main multiple logistic model") |>
  cols_width(Assumption ~ px(150), `Diagnostic method` ~ px(220),
             `Actual findings` ~ px(260), Interpretation ~ px(180),
             `Corrective action` ~ px(220))
save_gt(assumption_gt, "table_assumptions")

# Sensitivity-analysis table
sens_gt <- sens_compare |>
  filter(term != "(Intercept)") |>
  transmute(Term = term,
            `OR (all data)` = sprintf("%.2f (%.2f to %.2f)", or_full, lo_full, hi_full),
            `OR without Cook's D > 8/n` = ifelse(is.na(or_s2), "Not estimable (separation)",
                                                 sprintf("%.2f (%.2f to %.2f)", or_s2, lo_s2, hi_s2)),
            `Leave-one-out range of OR` = sprintf("%.2f to %.2f", loo_min, loo_max)) |>
  gt() |>
  tab_header(title = "Sensitivity of adjusted odds ratios to influential observations") |>
  tab_source_note("ORs with Wald 95% CIs. Leave-one-out: each Cook's-flagged observation removed one at a time.")
save_gt(sens_gt, "table_sensitivity")

# Outcome 2 (attitude): assumption table, ML vs Firth, sensitivity
save_gt(assumption_tbl_att |> gt() |>
          tab_header(title = "Assumption-checking summary, attitude model"),
        "table_assumptions_attitude")
firth_gt <- firth_compare |>
  filter(term != "(Intercept)") |>
  transmute(Term = term_label_generic(term, dat, att_predictors),
            `Maximum likelihood OR (95% CI)` = sprintf("%.2f (%.2f to %.2f)", or_ml, lo_ml, hi_ml),
            `ML p` = fmt_p(p_ml),
            `Firth OR (95% CI)` = sprintf("%.2f (%.2f to %.2f)", or_firth, lo_firth, hi_firth),
            `Firth p` = fmt_p(p_firth)) |>
  gt() |>
  tab_header(title = "Attitude model: maximum likelihood vs Firth penalised estimates") |>
  tab_source_note("ML CIs are profile-likelihood; Firth CIs are Wald intervals from brglm2.")
save_gt(firth_gt, "table_attitude_ml_vs_firth")

# Index of outputs
output_index <- tibble(
  folder = c(rep(dir_tab, length(list.files(dir_tab))),
             rep(dir_fig, length(list.files(dir_fig)))),
  file = c(list.files(dir_tab), list.files(dir_fig))
)
readr::write_csv(output_index, file.path("outputs", "output_index.csv"))

writeLines(capture.output(sessionInfo()), file.path("outputs", "session_info.txt"))
