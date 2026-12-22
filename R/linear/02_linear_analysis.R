# =============================================================================
# 02_linear_analysis.R
# Dataset 1: multiple linear regression of quality of life (qol)
# Parts B (EDA), C (models), D (model checking) and E (results).
# The same code, with narrative, is in regression_assignment.qmd.
# =============================================================================

library(tidyverse)
library(here)
library(gtsummary)
library(broom)
library(corrplot)
library(lmtest)

# ---- Read data --------------------------------------------------------------
dataset1 <- read_csv(here("data", "dataset1_linear.csv"), show_col_types = FALSE) %>%
  mutate(obesity = factor(obesity, levels = c("not obese", "obese")))

# ---- Part B: exploratory data analysis --------------------------------------
# Summary statistics: mean (SD), median (IQR), n (%)
dataset1 %>%
  select(-id) %>%
  tbl_summary(by = obesity,
              type = all_continuous() ~ "continuous2",
              statistic = all_continuous() ~ c("{mean} ({sd})",
                                               "{median} ({p25}, {p75})")) %>%
  add_overall()

# Histograms
dataset1 %>%
  pivot_longer(c(qol, years_working, phys_activity)) %>%
  ggplot(aes(value)) +
  geom_histogram(bins = 25) +
  facet_wrap(~ name, scales = "free")

# Box plots by obesity
dataset1 %>%
  pivot_longer(c(qol, years_working, phys_activity)) %>%
  ggplot(aes(obesity, value)) +
  geom_boxplot() +
  facet_wrap(~ name, scales = "free_y")

# Scatter plots
ggplot(dataset1, aes(phys_activity, qol, colour = obesity)) +
  geom_point() + geom_smooth(method = "lm", se = FALSE)
ggplot(dataset1, aes(years_working, qol, colour = obesity)) +
  geom_point() + geom_smooth(method = "lm", se = FALSE)

# Bar plot
ggplot(dataset1, aes(obesity)) + geom_bar()

# Correlation matrix
cor1 <- cor(dataset1 %>% select(qol, years_working, phys_activity))
round(cor1, 2)
corrplot(cor1, method = "number")

# ---- Part C: regression models ----------------------------------------------
lin_m1 <- lm(qol ~ years_working + phys_activity + obesity, data = dataset1)
lin_m2 <- lm(qol ~ years_working + phys_activity + obesity + phys_activity:obesity,
             data = dataset1)

tidy(lin_m1, conf.int = TRUE)
tidy(lin_m2, conf.int = TRUE)
glance(lin_m1)
glance(lin_m2)

# Model comparison: partial F test
anova(lin_m1, lin_m2)

# ---- Part D: model checking (Model 2) ---------------------------------------
par(mfrow = c(2, 2)); plot(lin_m2); par(mfrow = c(1, 1))  # linearity, normality, variance

# Linearity: do squared terms improve the model? (partial F test)
lin_m2_quad <- update(lin_m2, . ~ . + I(years_working^2) + I(phys_activity^2) +
                        I(phys_activity^2):obesity)
anova(lin_m2, lin_m2_quad)

shapiro.test(residuals(lin_m2))   # normality
bptest(lin_m2)                    # homoscedasticity
dwtest(lin_m2)                    # independence (autocorrelation)

# Influence: Cook's distance, DFBETAS, leverage
n <- nobs(lin_m2)
k <- length(coef(lin_m2)) - 1
infl <- tibble(id = dataset1$id,
               cooks = cooks.distance(lin_m2),
               leverage = hatvalues(lin_m2),
               max_dfbetas = apply(abs(dfbetas(lin_m2)), 1, max))

infl %>%
  summarise(cooks_flag = sum(cooks > 4 / n),
            leverage_flag = sum(leverage > 2 * (k + 1) / n),
            dfbetas_flag = sum(max_dfbetas > 2 / sqrt(n)))

# Sensitivity: refit without points flagged by Cook's distance
lin_m2_drop <- update(lin_m2, data = dataset1 %>% filter(infl$cooks <= 4 / n))
cbind(all_data = coef(lin_m2), without_flagged = coef(lin_m2_drop))

# ---- Part E: results --------------------------------------------------------
tbl_merge(
  list(tbl_regression(lin_m1) %>% add_glance_table(include = c(r.squared, adj.r.squared, statistic)),
       tbl_regression(lin_m2) %>% add_glance_table(include = c(r.squared, adj.r.squared, statistic))),
  tab_spanner = c("**Model 1**", "**Model 2**")
)

# Interaction plot: predicted QOL vs physical activity by obesity
grid <- expand_grid(phys_activity = seq(0, 10, 0.1),
                    obesity = factor(c("not obese", "obese"), levels = c("not obese", "obese")),
                    years_working = mean(dataset1$years_working))
pred <- bind_cols(grid, as_tibble(predict(lin_m2, grid, interval = "confidence")))

ggplot(pred, aes(phys_activity, fit, colour = obesity, fill = obesity)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1) +
  labs(x = "Physical activity score", y = "Predicted QOL")

# Activity slope in each obesity group, with 95% CI
# (obese slope = phys_activity + interaction; Var(a + b) = Var(a) + Var(b) + 2Cov(a, b))
V <- vcov(lin_m2)
b <- coef(lin_m2)
slopes <- tibble(
  group = c("not obese", "obese"),
  slope = c(b["phys_activity"], b["phys_activity"] + b["phys_activity:obesityobese"]),
  se = c(sqrt(V["phys_activity", "phys_activity"]),
         sqrt(V["phys_activity", "phys_activity"] +
                V["phys_activity:obesityobese", "phys_activity:obesityobese"] +
                2 * V["phys_activity", "phys_activity:obesityobese"]))
) %>%
  mutate(ci_low = slope - qt(0.975, df.residual(lin_m2)) * se,
         ci_high = slope + qt(0.975, df.residual(lin_m2)) * se)
slopes

# Obesity difference at the mean activity score (not at activity 0, which is an extrapolation)
a <- mean(dataset1$phys_activity)
L <- c(0, 0, 0, 1, a)                       # intercept, years, activity, obese, interaction
gap <- sum(L * coef(lin_m2))
gap_se <- sqrt(drop(t(L) %*% vcov(lin_m2) %*% L))
c(gap = gap, low = gap - qt(0.975, df.residual(lin_m2)) * gap_se,
  high = gap + qt(0.975, df.residual(lin_m2)) * gap_se)

# Robustness of the interaction: HC3 robust standard error (car::hccm)
se_hc3 <- sqrt(car::hccm(lin_m2, type = "hc3")["phys_activity:obesityobese", "phys_activity:obesityobese"])
coef(lin_m2)["phys_activity:obesityobese"] + c(-1, 1) * qt(0.975, df.residual(lin_m2)) * se_hc3
