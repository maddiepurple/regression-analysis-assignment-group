# =============================================================================
# run_all.R
# Runs every analysis script in order, from the project root.
#   Linear regression (Dataset 1, simulated):   R/linear/
#   Logistic regression (Dataset 2, real survey): R/logistic/
# The Quarto report (regression_assignment.qmd) runs the same code.
# =============================================================================

# Linear regression: simulate Dataset 1, then analyse it
source(file.path("R", "linear", "01_generate_data.R"))
source(file.path("R", "linear", "02_linear_analysis.R"))

# Logistic regression: scripts 01 to 09 (each one sources 00_setup.R)
for (f in sort(list.files(file.path("R", "logistic"), pattern = "^0[1-9]_.*\\.R$",
                          full.names = TRUE))) {
  message("Running ", f)
  source(f)
}

message("Done. Tables and figures from the logistic scripts are in outputs/.")
