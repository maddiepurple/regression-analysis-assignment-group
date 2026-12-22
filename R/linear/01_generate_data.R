# =============================================================================
# 01_generate_data.R
# Part A: simulate Dataset 1 (400 observations) for linear regression
#   outcome: qol (0-100), with a phys_activity x obesity interaction
# (Dataset 2 for logistic regression uses real MPH dissertation data instead:
#  see R/00_prepare_sleep_data.R)
# Code drafted with generative AI (Claude, Anthropic) and checked by the group.
# =============================================================================

library(tidyverse)
library(here)

set.seed(2024)   # makes the simulation reproducible
n <- 400

# -----------------------------------------------------------------------------
# Helper: simulate the three covariates
# -----------------------------------------------------------------------------
make_covariates <- function(n) {
  tibble(
    # Years working: anywhere in a 0-40 year career
    years_working = round(runif(n, min = 0, max = 40), 1),
    # Physical activity score: most people moderate (mean 5, SD 2), kept in 0-10
    phys_activity = round(pmin(pmax(rnorm(n, mean = 5, sd = 2), 0), 10), 1)
  ) %>%
    mutate(
      # Less active people are more likely to be obese (about 30% obese overall)
      p_obese = plogis(-0.85 - 0.35 * (phys_activity - 5)),
      obesity = if_else(rbinom(n, 1, p_obese) == 1, "obese", "not obese"),
      obesity = factor(obesity, levels = c("not obese", "obese"))
    ) %>%
    select(-p_obese)
}

# -----------------------------------------------------------------------------
# Dataset 1: linear regression
# True model:
#   qol = 55 - 0.25*years + 3*activity - 10*obese + 1.5*activity*obese + error
#   error ~ Normal(0, SD = 8); qol kept within 0-100
# Story: activity raises QOL, and more strongly in obese people.
# -----------------------------------------------------------------------------
true_linear <- c(intercept = 55, years_working = -0.25, phys_activity = 3,
                 obese = -10, interaction = 1.5, error_sd = 8)

dataset1 <- make_covariates(n) %>%
  mutate(
    obese = as.numeric(obesity == "obese"),
    qol = true_linear["intercept"] +
      true_linear["years_working"] * years_working +
      true_linear["phys_activity"] * phys_activity +
      true_linear["obese"] * obese +
      true_linear["interaction"] * phys_activity * obese +
      rnorm(n, mean = 0, sd = true_linear["error_sd"]),
    qol = round(pmin(pmax(qol, 0), 100), 1)
  ) %>%
  mutate(id = row_number(), .before = 1) %>%
  select(id, qol, years_working, phys_activity, obesity)

# -----------------------------------------------------------------------------
# Quick checks: ranges and proportions match the specification
# -----------------------------------------------------------------------------
summary(dataset1)
prop.table(table(dataset1$obesity))

# -----------------------------------------------------------------------------
# Save raw data
# -----------------------------------------------------------------------------
write_csv(dataset1, here("data", "dataset1_linear.csv"))
