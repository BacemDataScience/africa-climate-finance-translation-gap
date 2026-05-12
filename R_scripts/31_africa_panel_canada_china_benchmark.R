# ============================================================
# 31_africa_panel_canada_china_benchmark.R
# Final paper strategy:
# Africa = main econometric panel
# China & Canada = benchmark/comparative cases
# ============================================================

packages <- c(
  "readr", "dplyr", "tidyr", "ggplot2", "plm", "lmtest",
  "sandwich", "broom", "car", "scales", "forcats",
  "cluster", "ggrepel"
)

to_install <- packages[!sapply(packages, requireNamespace, quietly = TRUE)]
if(length(to_install) > 0){
  install.packages(to_install, repos = "https://cloud.r-project.org")
}
invisible(lapply(packages, library, character.only = TRUE))

# -----------------------------
# 1. Paths
# -----------------------------
base_dir <- "D:/Papers/2026/Dhekra"
data_dir <- file.path(base_dir, "data_processed")

out_dir <- file.path(base_dir, "results", "final_africa_benchmark")
tables_main <- file.path(out_dir, "tables_main")
figures_main <- file.path(out_dir, "figures_main")
tables_sup <- file.path(out_dir, "tables_supplementary")
figures_sup <- file.path(out_dir, "figures_supplementary")
diagnostics_dir <- file.path(out_dir, "diagnostics")

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_main, recursive = TRUE, showWarnings = FALSE)
dir.create(figures_main, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_sup, recursive = TRUE, showWarnings = FALSE)
dir.create(figures_sup, recursive = TRUE, showWarnings = FALSE)
dir.create(diagnostics_dir, recursive = TRUE, showWarnings = FALSE)

# -----------------------------
# 2. Colours and theme
# -----------------------------
pal_main <- c(
  "Africa" = "#E76F51",
  "China" = "#2A9D8F",
  "Canada" = "#457B9D"
)

col_blue <- "#277DA1"
col_green <- "#43AA8B"
col_orange <- "#F8961E"
col_red <- "#F94144"
col_purple <- "#9B5DE5"
col_dark <- "#1D3557"

theme_paper <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 3, color = col_dark),
      plot.subtitle = element_text(size = base_size, color = "#495057"),
      axis.title = element_text(face = "bold", color = col_dark),
      axis.text = element_text(color = "#343A40"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E9ECEF"),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA)
    )
}

# -----------------------------
# 3. Load data
# -----------------------------
panel_final <- read_csv(
  file.path(data_dir, "panel_final.csv"),
  show_col_types = FALSE
)

df <- panel_final %>%
  mutate(
    group = case_when(
      sample_group == "Africa" ~ "Africa",
      sample_group == "China" ~ "China",
      sample_group == "Canada" ~ "Canada",
      TRUE ~ sample_group
    ),
    LnCF  = ln_climate_finance,
    LnDA  = log1p(digital_adoption),
    LnAIR = log1p(ai_readiness_index),
    LnGBI = ln_green_bond_usd,
    LnIQ  = log1p(institutional_quality),
    LnFD  = ln_fin_depth,
    LnGDP = ln_gdp_pc,
    LnPOP = ln_population,
    LnTrade = ln_trade_pct_gdp,
    LnCO2 = ln_co2,
    gb_dummy = if_else(green_bond_usd > 0, 1, 0),
    cf_dummy = if_else(climate_finance > 0, 1, 0),
    post_paris = if_else(year >= 2016, 1, 0)
  )

africa <- df %>% filter(group == "Africa")
benchmarks <- df %>% filter(group %in% c("Africa", "China", "Canada"))

write_csv(df, file.path(out_dir, "analysis_dataset_full.csv"))
write_csv(africa, file.path(out_dir, "analysis_dataset_africa.csv"))

# -----------------------------
# 4. Helper functions
# -----------------------------
star_p <- function(p) {
  case_when(
    is.na(p) ~ "",
    p < 0.01 ~ "***",
    p < 0.05 ~ "**",
    p < 0.10 ~ "*",
    TRUE ~ ""
  )
}

get_rsq <- function(model_object) {
  tryCatch({
    if (inherits(model_object, "plm")) {
      rs <- summary(model_object)$r.squared
      if ("rsq" %in% names(rs)) as.numeric(rs["rsq"]) else as.numeric(rs[1])
    } else {
      summary(model_object)$r.squared
    }
  }, error = function(e) NA_real_)
}

format_model <- function(model_object, model_name, robust = FALSE) {
  if (inherits(model_object, "plm")) {
    if (robust) {
      vc <- vcovHC(model_object, type = "HC1", cluster = "group")
      out <- coeftest(model_object, vcov = vc)
      tidy_out <- broom::tidy(out)
    } else {
      tidy_out <- broom::tidy(model_object)
    }
  } else {
    if (robust) {
      out <- coeftest(model_object, vcov = sandwich::vcovHC(model_object, type = "HC1"))
      tidy_out <- broom::tidy(out)
    } else {
      tidy_out <- broom::tidy(model_object)
    }
  }
  
  tidy_out %>%
    mutate(
      model = model_name,
      estimate_fmt = paste0(round(estimate, 3), star_p(p.value), " (", round(std.error, 3), ")")
    ) %>%
    select(model, term, estimate, std.error, statistic, p.value, estimate_fmt)
}

make_wide_table <- function(long_df, stats_df = NULL) {
  tab <- long_df %>%
    select(model, term, estimate_fmt) %>%
    pivot_wider(names_from = model, values_from = estimate_fmt)
  
  if (!is.null(stats_df)) {
    tab <- bind_rows(tab, stats_df)
  }
  tab
}

# -----------------------------
# 5. Table 2: Descriptive statistics, full sample
# -----------------------------
table2 <- df %>%
  select(LnCF, LnDA, LnAIR, LnGBI, LnIQ, LnFD, LnGDP, LnPOP) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "value") %>%
  group_by(Variable) %>%
  summarise(
    Obs = sum(!is.na(value)),
    Mean = mean(value, na.rm = TRUE),
    `Std. Dev.` = sd(value, na.rm = TRUE),
    Min = min(value, na.rm = TRUE),
    Max = max(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

write_csv(table2, file.path(tables_main, "Table2_descriptive_statistics_full_sample.csv"))

# Supplementary descriptive by group
desc_group <- df %>%
  filter(group %in% c("Africa", "China", "Canada")) %>%
  select(group, LnCF, LnDA, LnAIR, LnGBI, LnIQ, LnFD, LnGDP, LnPOP) %>%
  pivot_longer(-group, names_to = "Variable", values_to = "value") %>%
  group_by(group, Variable) %>%
  summarise(
    Obs = sum(!is.na(value)),
    Mean = mean(value, na.rm = TRUE),
    SD = sd(value, na.rm = TRUE),
    Min = min(value, na.rm = TRUE),
    Max = max(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

write_csv(desc_group, file.path(tables_sup, "Supplementary_descriptive_by_group.csv"))

# -----------------------------
# 6. Figure 1: Data coverage
# -----------------------------
coverage <- table2 %>%
  mutate(Coverage_pct = round(Obs / nrow(df) * 100, 2))

write_csv(coverage, file.path(tables_main, "Figure1_data_coverage_values.csv"))

fig1 <- ggplot(coverage, aes(x = reorder(Variable, Coverage_pct), y = Coverage_pct, fill = Coverage_pct)) +
  geom_col(width = 0.75, show.legend = FALSE) +
  coord_flip() +
  scale_fill_gradient(low = "#A8DADC", high = "#1D3557") +
  labs(
    title = "Figure 1. Data coverage across variables in the panel dataset",
    subtitle = "Percentage of non-missing observations by variable",
    x = "Variable",
    y = "Non-missing observations (%)"
  ) +
  theme_paper()

ggsave(file.path(figures_main, "Figure1_data_coverage.png"), fig1, width = 9, height = 5.5, dpi = 300)

# -----------------------------
# 7. Figures 2 and 3: Distributions
# -----------------------------
fig2 <- ggplot(df, aes(x = LnCF)) +
  geom_histogram(bins = 40, fill = col_green, color = "white", alpha = 0.9) +
  labs(
    title = "Figure 2. Distribution of climate-related finance flows",
    subtitle = "Log-transformed climate finance",
    x = "LnCF",
    y = "Frequency"
  ) +
  theme_paper()

ggsave(file.path(figures_main, "Figure2_distribution_LnCF.png"), fig2, width = 9, height = 5.5, dpi = 300)

fig3 <- ggplot(df, aes(x = LnDA)) +
  geom_histogram(bins = 40, fill = col_orange, color = "white", alpha = 0.9) +
  labs(
    title = "Figure 3. Distribution of digital adoption",
    subtitle = "Log-transformed digital adoption",
    x = "LnDA",
    y = "Frequency"
  ) +
  theme_paper()

ggsave(file.path(figures_main, "Figure3_distribution_LnDA.png"), fig3, width = 9, height = 5.5, dpi = 300)

# -----------------------------
# 8. Africa model sample
# -----------------------------
# Main econometric sample excludes LnAIR because AI has limited coverage.
# AI is treated as restricted supplementary analysis.
africa_model_df <- africa %>%
  select(country, year, LnCF, LnDA, LnGBI, LnIQ, LnFD, LnGDP, LnPOP) %>%
  drop_na()

africa_ai_df <- africa %>%
  select(country, year, LnCF, LnDA, LnAIR, LnGBI, LnIQ, LnFD, LnGDP, LnPOP) %>%
  drop_na()

write_csv(africa_model_df, file.path(out_dir, "africa_main_model_sample.csv"))
write_csv(africa_ai_df, file.path(out_dir, "africa_AI_restricted_sample.csv"))

# -----------------------------
# 9. Table 3: Africa diagnostics
# -----------------------------
formula_main <- LnCF ~ LnDA + LnGBI + LnIQ + LnFD + LnGDP + LnPOP

pool_africa <- plm(
  formula_main,
  data = africa_model_df,
  index = c("country", "year"),
  model = "pooling"
)

re_africa <- plm(
  formula_main,
  data = africa_model_df,
  index = c("country", "year"),
  model = "random"
)

fe_africa <- plm(
  formula_main,
  data = africa_model_df,
  index = c("country", "year"),
  model = "within",
  effect = "twoways"
)

hetero_test <- bptest(pool_africa)
serial_test <- pbgtest(fe_africa)
hausman_test <- phtest(fe_africa, re_africa)

table3 <- tibble(
  Test = c("Heteroscedasticity test", "Serial correlation test", "Hausman test"),
  Statistic = c(
    as.numeric(hetero_test$statistic),
    as.numeric(serial_test$statistic),
    as.numeric(hausman_test$statistic)
  ),
  `p-value` = c(
    hetero_test$p.value,
    serial_test$p.value,
    hausman_test$p.value
  ),
  Decision = c(
    ifelse(hetero_test$p.value < 0.05, "Robust standard errors required", "No strong heteroscedasticity evidence"),
    ifelse(serial_test$p.value < 0.05, "Serial correlation detected; robust SE required", "No serial correlation evidence"),
    ifelse(hausman_test$p.value < 0.05, "Fixed effects preferred", "Random effects preferred")
  )
) %>%
  mutate(
    Statistic = round(Statistic, 3),
    `p-value` = signif(`p-value`, 3)
  )

write_csv(table3, file.path(tables_main, "Table3_africa_diagnostics.csv"))
capture.output(hetero_test, file = file.path(diagnostics_dir, "heteroscedasticity_test_africa.txt"))
capture.output(serial_test, file = file.path(diagnostics_dir, "serial_correlation_test_africa.txt"))
capture.output(hausman_test, file = file.path(diagnostics_dir, "hausman_test_africa.txt"))

# -----------------------------
# 10. Table 4: Africa correlation and VIF
# -----------------------------
corr_africa <- africa_model_df %>%
  select(LnDA, LnGBI, LnIQ, LnFD, LnGDP, LnPOP)

corr_mat <- cor(corr_africa, use = "pairwise.complete.obs") %>%
  round(3)

write.csv(corr_mat, file.path(tables_main, "Table4_africa_correlation_matrix.csv"), row.names = TRUE)

vif_lm <- lm(formula_main, data = africa_model_df)
vif_vals <- car::vif(vif_lm)

vif_table <- tibble(
  Variable = names(vif_vals),
  VIF = round(as.numeric(vif_vals), 3)
)

write_csv(vif_table, file.path(tables_main, "Table4_africa_vif_statistics.csv"))

# -----------------------------
# 11. Table 5: Africa baseline models
# -----------------------------
ols_africa <- lm(formula_main, data = africa_model_df)

ols_out <- format_model(ols_africa, "Pooled OLS", robust = FALSE)
re_out <- format_model(re_africa, "Random Effects", robust = FALSE)
fe_out <- format_model(fe_africa, "Fixed Effects", robust = FALSE)
fe_robust_out <- format_model(fe_africa, "FE Robust", robust = TRUE)

table5_long <- bind_rows(ols_out, re_out, fe_out, fe_robust_out)

table5_stats <- tibble(
  term = c("Observations", "Number of countries", "R-squared"),
  `Pooled OLS` = as.character(c(nobs(ols_africa), n_distinct(africa_model_df$country), round(get_rsq(ols_africa), 3))),
  `Random Effects` = as.character(c(nobs(re_africa), n_distinct(africa_model_df$country), round(get_rsq(re_africa), 3))),
  `Fixed Effects` = as.character(c(nobs(fe_africa), n_distinct(africa_model_df$country), round(get_rsq(fe_africa), 3))),
  `FE Robust` = as.character(c(nobs(fe_africa), n_distinct(africa_model_df$country), round(get_rsq(fe_africa), 3)))
)

table5 <- make_wide_table(table5_long, table5_stats)

write_csv(table5_long, file.path(tables_sup, "Table5_africa_baseline_models_long.csv"))
write_csv(table5, file.path(tables_main, "Table5_africa_baseline_models.csv"))

# -----------------------------
# 12. Table 6: Africa mediation
# -----------------------------
med_gbi <- lm(
  LnGBI ~ LnDA + LnFD + LnGDP + LnPOP,
  data = africa_model_df
)

med_iq <- lm(
  LnIQ ~ LnDA + LnFD + LnGDP + LnPOP,
  data = africa_model_df
)

med_cf <- lm(
  LnCF ~ LnDA + LnGBI + LnIQ + LnFD + LnGDP + LnPOP,
  data = africa_model_df
)

med_gbi_out <- format_model(med_gbi, "LnGBI", robust = TRUE)
med_iq_out <- format_model(med_iq, "LnIQ", robust = TRUE)
med_cf_out <- format_model(med_cf, "LnCF", robust = TRUE)

table6_long <- bind_rows(med_gbi_out, med_iq_out, med_cf_out)

table6_stats <- tibble(
  term = c("Observations", "R-squared"),
  LnGBI = as.character(c(nobs(med_gbi), round(get_rsq(med_gbi), 3))),
  LnIQ = as.character(c(nobs(med_iq), round(get_rsq(med_iq), 3))),
  LnCF = as.character(c(nobs(med_cf), round(get_rsq(med_cf), 3)))
)

table6 <- make_wide_table(table6_long, table6_stats)

write_csv(table6_long, file.path(tables_sup, "Table6_africa_mediation_long.csv"))
write_csv(table6, file.path(tables_main, "Table6_africa_mediation_results.csv"))

# -----------------------------
# 13. Table 7: Africa moderation
# -----------------------------
africa_mod_df <- africa_model_df %>%
  mutate(LnDA_LnFD = LnDA * LnFD)

mod_formula <- LnCF ~ LnDA + LnFD + LnDA_LnFD + LnGBI + LnIQ + LnGDP + LnPOP

mod_fe <- plm(
  mod_formula,
  data = africa_mod_df,
  index = c("country", "year"),
  model = "within",
  effect = "twoways"
)

table7_long <- format_model(mod_fe, "LnCF", robust = TRUE)

table7 <- table7_long %>%
  select(term, estimate_fmt)

table7_stats <- tibble(
  term = c("Observations", "R-squared"),
  estimate_fmt = as.character(c(nobs(mod_fe), round(get_rsq(mod_fe), 3)))
)

table7 <- bind_rows(table7, table7_stats)

write_csv(table7_long, file.path(tables_sup, "Table7_africa_moderation_long.csv"))
write_csv(table7, file.path(tables_main, "Table7_africa_moderation_results.csv"))

# -----------------------------
# 14. Table 8: Africa full model
# -----------------------------
full_formula <- LnCF ~ LnDA + LnGBI + LnIQ + LnFD + LnDA_LnFD + LnGDP + LnPOP

full_fe <- plm(
  full_formula,
  data = africa_mod_df,
  index = c("country", "year"),
  model = "within",
  effect = "twoways"
)

table8_long <- format_model(full_fe, "LnCF", robust = TRUE)

table8 <- table8_long %>%
  select(term, estimate_fmt)

table8_stats <- tibble(
  term = c("Observations", "R-squared"),
  estimate_fmt = as.character(c(nobs(full_fe), round(get_rsq(full_fe), 3)))
)

table8 <- bind_rows(table8, table8_stats)

write_csv(table8_long, file.path(tables_sup, "Table8_africa_full_model_long.csv"))
write_csv(table8, file.path(tables_main, "Table8_africa_full_model.csv"))

# -----------------------------
# 15. Table 9: Canada-China-Africa benchmark comparison
# -----------------------------
table9 <- benchmarks %>%
  group_by(group) %>%
  summarise(
    Observations = n(),
    Countries = n_distinct(country),
    Mean_LnCF = mean(LnCF, na.rm = TRUE),
    Mean_LnDA = mean(LnDA, na.rm = TRUE),
    Mean_LnAIR = mean(LnAIR, na.rm = TRUE),
    Mean_LnGBI = mean(LnGBI, na.rm = TRUE),
    Mean_LnIQ = mean(LnIQ, na.rm = TRUE),
    Mean_LnFD = mean(LnFD, na.rm = TRUE),
    Mean_LnGDP = mean(LnGDP, na.rm = TRUE),
    Mean_LnPOP = mean(LnPOP, na.rm = TRUE),
    Zero_CF_share = mean(LnCF == 0, na.rm = TRUE),
    Zero_GBI_share = mean(LnGBI == 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

write_csv(table9, file.path(tables_main, "Table9_canada_china_africa_benchmark_comparison.csv"))

# -----------------------------
# 16. Table 10: Africa robustness checks
# -----------------------------
# 1 baseline FE
rob1_out <- format_model(fe_africa, "Baseline FE", robust = TRUE)

# 2 lagged predictors
lagged_africa <- africa %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    L1_LnDA = lag(LnDA, 1),
    L1_LnGBI = lag(LnGBI, 1),
    L1_LnIQ = lag(LnIQ, 1),
    L1_LnFD = lag(LnFD, 1),
    L1_LnGDP = lag(LnGDP, 1),
    L1_LnPOP = lag(LnPOP, 1)
  ) %>%
  ungroup() %>%
  select(country, year, LnCF, L1_LnDA, L1_LnGBI, L1_LnIQ, L1_LnFD, L1_LnGDP, L1_LnPOP) %>%
  drop_na()

lagged_fe <- plm(
  LnCF ~ L1_LnDA + L1_LnGBI + L1_LnIQ + L1_LnFD + L1_LnGDP + L1_LnPOP,
  data = lagged_africa,
  index = c("country", "year"),
  model = "within",
  effect = "twoways"
)

rob2_out <- format_model(lagged_fe, "Lagged IVs", robust = TRUE)

# 3 post-Paris
post_africa <- africa_model_df %>% filter(year >= 2016)

post_fe <- plm(
  formula_main,
  data = post_africa,
  index = c("country", "year"),
  model = "within",
  effect = "twoways"
)

rob3_out <- format_model(post_fe, "Post-2015", robust = TRUE)

# 4 AI-restricted Africa model
if(nrow(africa_ai_df) >= 30 && n_distinct(africa_ai_df$country) >= 2){
  ai_fe <- plm(
    LnCF ~ LnDA + LnAIR + LnGBI + LnIQ + LnFD + LnGDP + LnPOP,
    data = africa_ai_df,
    index = c("country", "year"),
    model = "within",
    effect = "twoways"
  )
  rob4_out <- format_model(ai_fe, "AI-restricted", robust = TRUE)
  ai_n <- nobs(ai_fe)
  ai_r2 <- round(get_rsq(ai_fe), 3)
} else {
  rob4_out <- tibble(
    model = "AI-restricted",
    term = c("LnDA", "LnAIR", "LnGBI", "LnIQ", "LnFD", "LnGDP", "LnPOP"),
    estimate = NA_real_,
    std.error = NA_real_,
    statistic = NA_real_,
    p.value = NA_real_,
    estimate_fmt = "Insufficient AI sample"
  )
  ai_n <- nrow(africa_ai_df)
  ai_r2 <- NA
}

table10_long <- bind_rows(rob1_out, rob2_out, rob3_out, rob4_out)

table10_stats <- tibble(
  term = c("Observations", "R-squared"),
  `Baseline FE` = as.character(c(nobs(fe_africa), round(get_rsq(fe_africa), 3))),
  `Lagged IVs` = as.character(c(nobs(lagged_fe), round(get_rsq(lagged_fe), 3))),
  `Post-2015` = as.character(c(nobs(post_fe), round(get_rsq(post_fe), 3))),
  `AI-restricted` = as.character(c(ai_n, ai_r2))
)

table10 <- make_wide_table(table10_long, table10_stats)

write_csv(table10_long, file.path(tables_sup, "Table10_africa_robustness_long.csv"))
write_csv(table10, file.path(tables_main, "Table10_africa_robustness_checks.csv"))

# -----------------------------
# 17. Figures 4–9: benchmark trends
# -----------------------------
trend_bench <- benchmarks %>%
  group_by(group, year) %>%
  summarise(
    avg_LnCF = mean(LnCF, na.rm = TRUE),
    avg_LnGBI = mean(LnGBI, na.rm = TRUE),
    avg_LnIQ = mean(LnIQ, na.rm = TRUE),
    avg_LnFD = mean(LnFD, na.rm = TRUE),
    avg_LnDA = mean(LnDA, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(trend_bench, file.path(tables_sup, "Benchmark_trend_values.csv"))

make_trend <- function(data, yvar, title, ylab, filename) {
  p <- ggplot(data, aes(x = year, y = .data[[yvar]], color = group)) +
    geom_line(linewidth = 1.25) +
    geom_point(size = 2, alpha = 0.85) +
    scale_color_manual(values = pal_main) +
    labs(
      title = title,
      subtitle = "Africa as main panel; China and Canada as benchmark cases",
      x = "Year",
      y = ylab,
      color = "Group"
    ) +
    theme_paper()
  
  ggsave(file.path(figures_main, filename), p, width = 9, height = 5.5, dpi = 300)
}

make_trend(trend_bench, "avg_LnGBI", "Figure 4. Average green bond issuance over time", "Average LnGBI", "Figure4_green_bond_trends.png")
make_trend(trend_bench, "avg_LnIQ", "Figure 5. Average institutional quality over time", "Average LnIQ", "Figure5_institutional_quality_trends.png")
make_trend(trend_bench, "avg_LnFD", "Figure 6. Average financial depth over time", "Average LnFD", "Figure6_financial_depth_trends.png")
make_trend(trend_bench, "avg_LnDA", "Figure 7. Average digital adoption over time", "Average LnDA", "Figure7_digital_adoption_trends.png")
make_trend(trend_bench, "avg_LnCF", "Figure 9. Average climate-related finance flows over time", "Average LnCF", "Figure9_climate_finance_trends.png")

fig8 <- ggplot(
  benchmarks %>% filter(!is.na(LnDA)),
  aes(x = group, y = LnDA, fill = group)
) +
  geom_boxplot(alpha = 0.85, width = 0.6, outlier.color = col_red, outlier.size = 2) +
  scale_fill_manual(values = pal_main) +
  labs(
    title = "Figure 8. Distribution of digital adoption across Africa, Canada, and China",
    subtitle = "Boxplot of LnDA by group",
    x = "Group",
    y = "LnDA"
  ) +
  theme_paper() +
  theme(legend.position = "none")

ggsave(file.path(figures_main, "Figure8_digital_adoption_boxplot.png"), fig8, width = 8, height = 5.5, dpi = 300)

# -----------------------------
# 18. Africa-specific figures
# -----------------------------
africa_heat <- africa %>%
  filter(!is.na(LnCF)) %>%
  group_by(country, year) %>%
  summarise(LnCF = mean(LnCF, na.rm = TRUE), .groups = "drop")

fig10 <- ggplot(africa_heat, aes(x = year, y = fct_reorder(country, LnCF, .fun = mean), fill = LnCF)) +
  geom_tile(color = "white", linewidth = 0.1) +
  scale_fill_gradient(low = "#F1FAEE", high = "#E63946", na.value = "grey90") +
  labs(
    title = "Figure 10. Africa country-year heatmap of climate-related finance",
    subtitle = "Darker colour indicates higher LnCF",
    x = "Year",
    y = "African country",
    fill = "LnCF"
  ) +
  theme_paper(base_size = 10) +
  theme(axis.text.y = element_text(size = 6))

ggsave(file.path(figures_main, "Figure10_africa_country_heatmap_LnCF.png"), fig10, width = 10, height = 9, dpi = 300)

africa_country_means <- africa %>%
  group_by(country) %>%
  summarise(
    avg_LnCF = mean(LnCF, na.rm = TRUE),
    avg_LnDA = mean(LnDA, na.rm = TRUE),
    avg_LnGBI = mean(LnGBI, na.rm = TRUE),
    avg_LnIQ = mean(LnIQ, na.rm = TRUE),
    avg_LnFD = mean(LnFD, na.rm = TRUE),
    avg_LnGDP = mean(LnGDP, na.rm = TRUE),
    zero_cf_share = mean(LnCF == 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  drop_na(avg_LnCF, avg_LnDA, avg_LnIQ, avg_LnFD, avg_LnGDP)

write_csv(africa_country_means, file.path(tables_sup, "Africa_country_means.csv"))

cluster_vars <- africa_country_means %>%
  select(avg_LnCF, avg_LnDA, avg_LnIQ, avg_LnFD, avg_LnGDP)

set.seed(123)
km <- kmeans(scale(cluster_vars), centers = 3, nstart = 50)

africa_clusters <- africa_country_means %>%
  mutate(cluster = factor(km$cluster))

write_csv(africa_clusters, file.path(tables_sup, "Africa_country_clusters.csv"))

fig11 <- ggplot(africa_clusters, aes(x = avg_LnDA, y = avg_LnCF, color = cluster, label = country)) +
  geom_point(size = 3, alpha = 0.85) +
  ggrepel::geom_text_repel(size = 3, max.overlaps = 20) +
  scale_color_manual(values = c("#E76F51", "#2A9D8F", "#457B9D")) +
  labs(
    title = "Figure 11. African country clusters by digital adoption and climate finance",
    subtitle = "Country-level averages clustered using climate finance, digital adoption, institutions, finance, and GDP",
    x = "Average LnDA",
    y = "Average LnCF",
    color = "Cluster"
  ) +
  theme_paper()

ggsave(file.path(figures_main, "Figure11_africa_country_clusters.png"), fig11, width = 9, height = 6, dpi = 300)

# Supplementary scatter plots
scatter1 <- ggplot(africa_country_means, aes(x = avg_LnDA, y = avg_LnCF)) +
  geom_point(color = col_orange, size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, color = col_dark) +
  ggrepel::geom_text_repel(aes(label = country), size = 3, max.overlaps = 15) +
  labs(
    title = "Supplementary Figure. Digital adoption and climate finance in Africa",
    x = "Average LnDA",
    y = "Average LnCF"
  ) +
  theme_paper()

ggsave(file.path(figures_sup, "Supp_scatter_africa_LnDA_LnCF.png"), scatter1, width = 9, height = 6, dpi = 300)

scatter2 <- ggplot(africa_country_means, aes(x = avg_LnIQ, y = avg_LnCF)) +
  geom_point(color = col_green, size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, color = col_dark) +
  ggrepel::geom_text_repel(aes(label = country), size = 3, max.overlaps = 15) +
  labs(
    title = "Supplementary Figure. Institutional quality and climate finance in Africa",
    x = "Average LnIQ",
    y = "Average LnCF"
  ) +
  theme_paper()

ggsave(file.path(figures_sup, "Supp_scatter_africa_LnIQ_LnCF.png"), scatter2, width = 9, height = 6, dpi = 300)

scatter3 <- ggplot(africa_country_means, aes(x = avg_LnFD, y = avg_LnCF)) +
  geom_point(color = col_purple, size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, color = col_dark) +
  ggrepel::geom_text_repel(aes(label = country), size = 3, max.overlaps = 15) +
  labs(
    title = "Supplementary Figure. Financial depth and climate finance in Africa",
    x = "Average LnFD",
    y = "Average LnCF"
  ) +
  theme_paper()

ggsave(file.path(figures_sup, "Supp_scatter_africa_LnFD_LnCF.png"), scatter3, width = 9, height = 6, dpi = 300)

# -----------------------------
# 19. README and console output
# -----------------------------
notes <- c(
  "Final Africa Panel + Canada/China Benchmark Package",
  "===================================================",
  "",
  paste0("Full sample observations: ", nrow(df)),
  paste0("Full sample countries: ", n_distinct(df$country)),
  paste0("Africa observations: ", nrow(africa)),
  paste0("Africa countries: ", n_distinct(africa$country)),
  paste0("Africa main model observations: ", nrow(africa_model_df)),
  paste0("Africa main model countries: ", n_distinct(africa_model_df$country)),
  paste0("Africa AI-restricted observations: ", nrow(africa_ai_df)),
  paste0("Africa AI-restricted countries: ", n_distinct(africa_ai_df$country)),
  "",
  "Design note:",
  "Africa is used for main econometric panel estimation because it provides sufficient country-year variation.",
  "China and Canada are used as benchmark cases through descriptive statistics and trend comparisons.",
  "This avoids invalid fixed-effects estimation on single-country samples.",
  "",
  "Main tables are in tables_main.",
  "Main figures are in figures_main.",
  "Supplementary outputs are in tables_supplementary and figures_supplementary."
)

writeLines(notes, file.path(out_dir, "README_final_strategy.txt"))

cat("\n============================================================\n")
cat("Final Africa Panel + Canada/China Benchmark package completed.\n")
cat("Output folder:\n", out_dir, "\n")
cat("Main tables:\n", tables_main, "\n")
cat("Main figures:\n", figures_main, "\n")
cat("============================================================\n")