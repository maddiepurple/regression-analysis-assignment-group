# =============================================================================
# 03_eda.R
# PHASE 3 (EXPLORE): descriptive statistics, Table 1, Table 2 and EDA figures.
# =============================================================================

source(file.path("R", "logistic", "00_setup.R"))
dat <- readRDS(path_clean_rds)

cont_vars <- c("age", "years_service")
cat_vars  <- c("gender", "marital_status", "marital_gp", "edu_gp", "prof_gp",
               "dept_group", "adolescence_course", "oku_course", "treat_oku",
               "family_oku", "attitude", "knowledge_f")

# ---- A. Summary statistics: continuous variables ------------------------------
cont_summary <- dat |>
  select(all_of(cont_vars)) |>
  pivot_longer(everything(), names_to = "variable") |>
  group_by(variable) |>
  summarise(
    n = sum(!is.na(value)), mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE), median = median(value, na.rm = TRUE),
    q1 = quantile(value, 0.25, na.rm = TRUE),
    q3 = quantile(value, 0.75, na.rm = TRUE),
    iqr = IQR(value, na.rm = TRUE), min = min(value, na.rm = TRUE),
    max = max(value, na.rm = TRUE),
    skewness = mean((value - mean(value))^3) / sd(value)^3,
    .groups = "drop"
  ) |>
  mutate(variable = unlist(var_labels[variable]))

# Same statistics by knowledge group
cont_by_outcome <- dat |>
  select(knowledge_f, all_of(cont_vars)) |>
  pivot_longer(-knowledge_f, names_to = "variable") |>
  group_by(variable, knowledge_f) |>
  summarise(n = n(), mean = mean(value), sd = sd(value),
            median = median(value), q1 = quantile(value, .25),
            q3 = quantile(value, .75), iqr = IQR(value),
            min = min(value), max = max(value), .groups = "drop")

# ---- A. Summary statistics: categorical variables -----------------------------
cat_summary <- purrr::map_dfr(cat_vars, function(v) {
  x <- dat[[v]]
  tibble(variable = var_labels[[sub("_f$", "", v)]] %||% v,
         level = levels(x),
         frequency = as.integer(table(x)),
         proportion = as.numeric(prop.table(table(x))),
         percent = 100 * proportion,
         missing = sum(is.na(x)))
})

readr::write_csv(cont_summary, file.path(dir_tab, "summary_continuous.csv"))
readr::write_csv(cont_by_outcome, file.path(dir_tab, "summary_continuous_by_outcome.csv"))
readr::write_csv(cat_summary, file.path(dir_tab, "summary_categorical.csv"))

# ---- Table 1 (overall) and Table 2 (by outcome) --------------------------------
tbl_vars <- c("age", "years_service", "gender", "marital_status", "edu_gp",
              "prof_gp", "dept_group", "adolescence_course", "oku_course",
              "treat_oku", "family_oku", "attitude")

table1 <- dat |>
  select(all_of(tbl_vars), knowledge_f) |>
  tbl_summary(
    type = list(all_continuous() ~ "continuous2"),
    statistic = list(all_continuous() ~ c("{mean} ({sd})",
                                          "{median} ({p25}, {p75})",
                                          "{min}, {max}"),
                     all_categorical() ~ "{n} ({p}%)"),
    label = list(knowledge_f ~ "Knowledge (outcome)"),
    digits = list(all_continuous() ~ 1, all_categorical() ~ c(0, 1)),
    missing = "always", missing_text = "Missing"
  ) |>
  modify_header(label ~ "**Characteristic**") |>
  bold_labels()

table2 <- dat |>
  select(all_of(tbl_vars), knowledge_f) |>
  tbl_summary(
    by = knowledge_f,
    type = list(all_continuous() ~ "continuous2"),
    statistic = list(all_continuous() ~ c("{mean} ({sd})",
                                          "{median} ({p25}, {p75})"),
                     all_categorical() ~ "{n} ({p}%)"),
    digits = list(all_continuous() ~ 1, all_categorical() ~ c(0, 1)),
    percent = "row", missing = "no"
  ) |>
  add_overall() |>
  # Wilcoxon rank-sum for continuous; chi-squared, or Fisher's exact test
  # when expected counts are < 5
  add_p(test = list(all_continuous() ~ "wilcox.test")) |>
  modify_spanning_header(c("stat_1", "stat_2") ~ "**Knowledge**") |>
  modify_header(label ~ "**Characteristic**") |>
  bold_labels()

save_gt(as_gt(table1), "table1_overall")
save_gt(as_gt(table2), "table2_by_knowledge")

# ---- B1. Histograms --------------------------------------------------------------
hist_one <- function(v, binwidth) {
  ggplot(dat, aes(.data[[v]])) +
    geom_histogram(binwidth = binwidth, fill = col_main, colour = "white",
                   boundary = 0) +
    geom_vline(xintercept = mean(dat[[v]]), linetype = "dashed",
               colour = col_accent) +
    geom_vline(xintercept = median(dat[[v]]), colour = "grey20") +
    labs(title = paste("Distribution of", tolower(var_labels[[v]])),
         subtitle = "Dashed line = mean, solid line = median",
         x = var_labels[[v]], y = "Number of respondents")
}
fig_hist <- hist_one("age", 2) + hist_one("years_service", 2) +
  plot_annotation(caption = "Source: survey data, n = 258.")
save_fig(fig_hist, "fig01_histograms", width = 10, height = 4.5)

# Histograms by outcome (overlaid density-scaled)
fig_hist_outcome <- dat |>
  pivot_longer(all_of(cont_vars)) |>
  mutate(name = unlist(var_labels[name])) |>
  ggplot(aes(value, fill = knowledge_f)) +
  geom_histogram(binwidth = 2, position = "identity", alpha = 0.6,
                 colour = "white", boundary = 0) +
  facet_wrap(~name, scales = "free_x") +
  scale_fill_manual(values = col_outcome, name = "Knowledge") +
  labs(title = "Continuous predictors by knowledge level",
       x = "Years", y = "Number of respondents")
save_fig(fig_hist_outcome, "fig02_histograms_by_outcome", width = 10)

# ---- B2. Box plots ---------------------------------------------------------------
box_long <- dat |>
  select(all_of(cont_vars), knowledge_f, gender, prof_gp, dept_group,
         edu_gp, treat_oku) |>
  pivot_longer(all_of(cont_vars), names_to = "cont", values_to = "value") |>
  mutate(cont = unlist(var_labels[cont]))

fig_box_outcome <- ggplot(box_long, aes(knowledge_f, value, fill = knowledge_f)) +
  geom_boxplot(width = 0.55, outlier.shape = 21, alpha = 0.85) +
  geom_jitter(width = 0.12, alpha = 0.25, size = 0.9) +
  facet_wrap(~cont, scales = "free_y") +
  scale_fill_manual(values = col_outcome, guide = "none") +
  labs(title = "Age and years of service by knowledge level",
       x = "Knowledge", y = "Years")
save_fig(fig_box_outcome, "fig03_boxplots_by_outcome", width = 9)

box_group <- function(g) {
  ggplot(box_long, aes(.data[[g]], value, fill = knowledge_f)) +
    geom_boxplot(width = 0.6, outlier.shape = 21, alpha = 0.85,
                 position = position_dodge(0.7)) +
    facet_wrap(~cont, scales = "free_y") +
    scale_fill_manual(values = col_outcome, name = "Knowledge") +
    labs(title = paste("Age and years of service by",
                       tolower(var_labels[[g]]), "and knowledge"),
         x = var_labels[[g]], y = "Years")
}
fig_box_groups <- (box_group("prof_gp") / box_group("gender") /
                     box_group("dept_group")) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")
save_fig(fig_box_groups, "fig04_boxplots_by_groups", width = 9, height = 11)

# ---- B3. Scatter plot --------------------------------------------------------------
fig_scatter <- ggplot(dat, aes(age, years_service, colour = knowledge_f)) +
  geom_jitter(width = 0.25, height = 0.25, alpha = 0.7) +
  geom_smooth(aes(group = 1), method = "loess", formula = y ~ x,
              colour = "grey20", se = TRUE) +
  scale_colour_manual(values = col_outcome, name = "Knowledge") +
  labs(title = "Years of service against age",
       subtitle = sprintf("Pearson r = %.2f; points jittered slightly to show overlap",
                          cor(dat$age, dat$years_service)),
       x = "Age (years)", y = "Years of service (years)")
save_fig(fig_scatter, "fig05_scatter_age_service")

# ---- B4. Bar plots -------------------------------------------------------------------
bar_vars <- c("gender", "marital_gp", "edu_gp", "prof_gp", "dept_group",
              "adolescence_course", "oku_course", "treat_oku", "family_oku",
              "attitude")
bar_long <- dat |>
  select(all_of(bar_vars), knowledge_f) |>
  mutate(across(everything(), as.character)) |>
  pivot_longer(all_of(bar_vars), names_to = "variable", values_to = "level") |>
  mutate(variable = factor(unlist(var_labels[variable]),
                           levels = unlist(var_labels[bar_vars])),
         # keep the reference category first, as in the factor definitions
         level = factor(level, levels = unique(unlist(lapply(dat[bar_vars], levels)))))

fig_bar_freq <- bar_long |>
  count(variable, level) |>
  group_by(variable) |> mutate(pct = n / sum(n)) |> ungroup() |>
  ggplot(aes(level, n)) +
  geom_col(fill = col_main, width = 0.65) +
  geom_text(aes(label = sprintf("%d\n(%.0f%%)", n, 100 * pct)),
            vjust = -0.15, size = 3, lineheight = 0.9) +
  facet_wrap(~variable, scales = "free_x", ncol = 4) +
  scale_x_discrete(labels = label_wrap(12)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3))) +
  labs(title = "Frequencies of categorical predictors",
       x = NULL, y = "Number of respondents")
save_fig(fig_bar_freq, "fig06_bar_frequencies", width = 11, height = 7.5)

fig_bar_prop <- bar_long |>
  count(variable, level, knowledge_f) |>
  group_by(variable, level) |> mutate(prop = n / sum(n), tot = sum(n)) |>
  ungroup() |>
  ggplot(aes(level, prop, fill = knowledge_f)) +
  geom_col(width = 0.65) +
  geom_text(data = ~ filter(.x, knowledge_f == "Good"),
            aes(label = percent(prop, 1)), position = position_stack(vjust = 0.5),
            colour = "white", size = 3) +
  facet_wrap(~variable, scales = "free_x", ncol = 4) +
  scale_x_discrete(labels = label_wrap(12)) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = col_outcome, name = "Knowledge") +
  labs(title = "Proportion with good knowledge within each category",
       x = NULL, y = "Proportion of respondents")
save_fig(fig_bar_prop, "fig07_bar_proportions_by_outcome", width = 11, height = 7.5)

# ---- B5. Correlation matrices ------------------------------------------------------
# Pearson for the two continuous predictors.
pearson_cont <- cor(dat[cont_vars], method = "pearson")
pearson_test <- cor.test(dat$age, dat$years_service, method = "pearson")
spearman_cont <- cor(dat[cont_vars], method = "spearman")

# Spearman matrix across all predictors coded numerically (binary as 0/1,
# education as ordinal 0/1/2). For two binary variables this equals the phi
# coefficient; for binary-continuous pairs it is a rank point-biserial.
num_dat <- dat |>
  transmute(
    `Age` = age, `Years of service` = years_service,
    `Male` = as.integer(gender == "Male"),
    `Married` = as.integer(marital_gp == "Married"),
    `Education (ordinal)` = as.integer(edu_gp) - 1,
    `Doctor` = as.integer(prof_gp == "Doctor"),
    `Non-surgical dept` = as.integer(dept_group == "Non-surgical"),
    `Adolescence course` = as.integer(adolescence_course == "Yes"),
    `OKU course` = as.integer(oku_course == "Yes"),
    `Treated OKU` = as.integer(treat_oku == "Yes"),
    `OKU family member` = as.integer(family_oku == "Yes")
  )
spearman_all <- cor(num_dat, method = "spearman")
pearson_all  <- cor(num_dat, method = "pearson")

cor_strength <- function(r) cut(abs(r), c(-Inf, 0.3, 0.5, 0.7, Inf),
                                labels = c("Weak", "Moderate", "Strong", "Very strong"),
                                right = FALSE)
cor_pairs <- as.data.frame(as.table(spearman_all)) |>
  filter(as.integer(Var1) < as.integer(Var2)) |>
  rename(var1 = Var1, var2 = Var2, spearman_rho = Freq) |>
  mutate(pearson_r = as.data.frame(as.table(pearson_all)) |>
           filter(as.integer(Var1) < as.integer(Var2)) |> pull(Freq),
         strength = cor_strength(spearman_rho)) |>
  arrange(desc(abs(spearman_rho)))
readr::write_csv(cor_pairs, file.path(dir_tab, "correlation_pairs.csv"))

heatmap_plot <- function(m, title) {
  as.data.frame(as.table(m)) |>
    ggplot(aes(Var1, Var2, fill = Freq)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%.2f", Freq)), size = 2.8) +
    scale_fill_gradient2(low = col_accent, mid = "white", high = col_main,
                         midpoint = 0, limits = c(-1, 1), name = "Correlation") +
    labs(title = title, x = NULL, y = NULL) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "right")
}
fig_corr <- heatmap_plot(spearman_all, "Spearman correlation matrix of predictors")
save_fig(fig_corr, "fig08_correlation_heatmap", width = 9, height = 7.5)

# =============================================================================
# PART B: OUTCOME 2 (ATTITUDE)
# =============================================================================
col_attitude <- c("Poor" = "#C8553D", "Good" = "#2D6A8F")

# Table 2b: characteristics by attitude (knowledge included as a predictor)
table2_att <- dat |>
  select(knowledge_f, all_of(setdiff(tbl_vars, "attitude")), attitude) |>
  tbl_summary(
    by = attitude,
    type = list(all_continuous() ~ "continuous2"),
    statistic = list(all_continuous() ~ c("{mean} ({sd})",
                                          "{median} ({p25}, {p75})"),
                     all_categorical() ~ "{n} ({p}%)"),
    label = list(knowledge_f ~ "Knowledge"),
    digits = list(all_continuous() ~ 1, all_categorical() ~ c(0, 1)),
    percent = "row", missing = "no"
  ) |>
  add_overall() |>
  add_p(test = list(all_continuous() ~ "wilcox.test")) |>
  modify_spanning_header(c("stat_1", "stat_2") ~ "**Attitude**") |>
  modify_header(label ~ "**Characteristic**") |>
  bold_labels()
save_gt(as_gt(table2_att), "table2b_by_attitude")

# Knowledge x attitude cross-tabulation
know_att_tab <- table(Knowledge = dat$knowledge_f, Attitude = dat$attitude)

# Box plots of continuous variables by attitude
fig_box_attitude <- dat |>
  pivot_longer(all_of(cont_vars), names_to = "cont", values_to = "value") |>
  mutate(cont = unlist(var_labels[cont])) |>
  ggplot(aes(attitude, value, fill = attitude)) +
  geom_boxplot(width = 0.55, outlier.shape = 21, alpha = 0.85) +
  geom_jitter(width = 0.12, alpha = 0.25, size = 0.9) +
  facet_wrap(~cont, scales = "free_y") +
  scale_fill_manual(values = col_attitude, guide = "none") +
  labs(title = "Age and years of service by attitude",
       x = "Attitude towards adolescents with disability", y = "Years")
save_fig(fig_box_attitude, "fig20_boxplots_by_attitude", width = 9)

# Proportion with good attitude in each category (knowledge included)
bar_vars_att <- c("knowledge_f", setdiff(bar_vars, "attitude"))
fig_bar_prop_att <- dat |>
  select(all_of(bar_vars_att), attitude) |>
  mutate(across(everything(), as.character)) |>
  pivot_longer(all_of(bar_vars_att), names_to = "variable", values_to = "level") |>
  mutate(variable = factor(unlist(var_labels[variable]),
                           levels = unlist(var_labels[bar_vars_att])),
         level = factor(level, levels = unique(unlist(lapply(dat[bar_vars_att], levels))))) |>
  count(variable, level, attitude) |>
  group_by(variable, level) |> mutate(prop = n / sum(n)) |> ungroup() |>
  mutate(attitude = factor(attitude, levels = c("Poor", "Good"))) |>
  ggplot(aes(level, prop, fill = attitude)) +
  geom_col(width = 0.65) +
  geom_text(data = ~ filter(.x, attitude == "Good"),
            aes(label = percent(prop, 1)), position = position_stack(vjust = 0.5),
            colour = "white", size = 3) +
  facet_wrap(~variable, scales = "free_x", ncol = 4) +
  scale_x_discrete(labels = label_wrap(12)) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = col_attitude, name = "Attitude") +
  labs(title = "Proportion with good attitude within each category",
       x = NULL, y = "Proportion of respondents")
save_fig(fig_bar_prop_att, "fig21_bar_proportions_by_attitude", width = 11, height = 7.5)
