# ============================================================
# 30_prepare_dhekra_section4_beautiful.R
# Prepare Tables 2–10 and Figures 1–8 for Dhekra's Section 4
# Uses panel_final.csv only, creates separate output folder
# ============================================================

# -----------------------------
# 0. Packages
# -----------------------------
packages <- c(
  "readr", "dplyr", "tidyr", "ggplot2", "plm",
  "lmtest", "sandwich", "broom", "car",
  "scales", "forcats"
)

to_install <- packages[!sapply(packages, requireNamespace, quietly = TRUE)]

if (length(to_install) > 0) {
  install.packages(to_install, repos = "https://cloud.r-project.org")
}

invisible(lapply(packages, library, character.only = TRUE))

# -----------------------------
# 1. Paths
# -----------------------------
base_dir <- "D:/Papers/2026/Dhekra"

data_dir <- file.path(base_dir, "data_processed")

out_dir <- file.path(base_dir, "results", "dhekra_section4_beautiful")
tab_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
diag_dir <- file.path(out_dir, "diagnostics")
notes_dir <- file.path(out_dir, "notes")

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(diag_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(notes_dir, recursive = TRUE, showWarnings = FALSE)

# -----------------------------
# 2. Beautiful plot style
# -----------------------------
pal_main <- c(
  "Africa" = "#E76F51",
  "China"  = "#2A9D8F",
  "Canada" = "#457B9D"
)

col_blue   <- "#277DA1"
col_green  <- "#43AA8B"
col_orange <- "#F8961E"
col_red    <- "#F94144"
col_purple <- "#9B5DE5"
col_yellow <- "#F9C74F"
col_dark   <- "#1D3557"

theme_beautiful <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 3, color = col_dark),
      plot.subtitle = element_text(size = base_size, color = "#495057"),
      axis.title = element_text(face = "bold", color = col_dark),
      axis.text = element_text(color = "#343A40"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E9ECEF"),
      legend.title = element_text(face = "bold"),
      legend.position = "bottom",
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA)
    )
}

# -----------------------------
# 3. Load final panel
# -----------------------------
panel_final <- read_csv(
  file.path(data_dir, "panel_final.csv"),
  show_col_types = FALSE
)

# -----------------------------
# 4. Prepare variables for Dhekra's tables
# -----------------------------
# IMPORTANT:
# These variable names follow Dhekra's requested tables.
# LnCF  = log(1 + climate finance)
# LnDA  = log(1 + digital adoption)
# LnAIR = log(1 + AI readiness)
# LnGBI = log(1 + green bond issuance)
# LnIQ  = log(1 + institutional quality)
# LnFD  = log(1 + financial depth)
# LnGDP = log(GDP per capita)
# LnPOP = log(population)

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

    LnDA_LnFD = LnDA * LnFD
  )

write_csv(df, file.path(out_dir, "section4_analysis_dataset.csv"))

# -----------------------------
# 5. Helper functions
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

format_model <- function(model_object, model_name, robust = FALSE, cluster = TRUE) {

  if (inherits(model_object, "plm")) {

    if (robust) {
      vc <- vcovHC(
        model_object,
        type = "HC1",
        cluster = ifelse(cluster, "group", "time")
      )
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
      estimate_fmt = paste0(
        round(estimate, 3),
        star_p(p.value),
        " (",
        round(std.error, 3),
        ")"
      )
    ) %>%
    select(model, term, estimate, std.error, statistic, p.value, estimate_fmt)
}

get_rsq <- function(model_object) {
  tryCatch({
    if (inherits(model_object, "plm")) {
      rs <- summary(model_object)$r.squared
      if ("rsq" %in% names(rs)) {
        as.numeric(rs["rsq"])
      } else {
        as.numeric(rs[1])
      }
    } else {
      summary(model_object)$r.squared
    }
  }, error = function(e) NA_real_)
}

get_n_country <- function(data) {
  dplyr::n_distinct(data$country)
}

safe_model <- function(expr) {
  tryCatch(expr, error = function(e) {
    message("Model failed: ", e$message)
    return(NULL)
  })
}

# -----------------------------
# 6. Table 2: Descriptive statistics
# -----------------------------
table2 <- df %>%
  select(LnCF, LnDA, LnAIR, LnGBI, LnIQ, LnFD, LnGDP, LnPOP) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "value") %>%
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

write_csv(table2, file.path(tab_dir, "Table2_descriptive_statistics.csv"))

# -----------------------------
# 7. Figure 1: Data coverage
# -----------------------------
coverage <- table2 %>%
  mutate(
    Coverage_pct = round(Obs / nrow(df) * 100, 2)
  )

write_csv(coverage, file.path(tab_dir, "Figure1_data_coverage_values.csv"))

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
  theme_beautiful()

ggsave(file.path(fig_dir, "Figure1_data_coverage.png"), fig1, width = 9, height = 5.5, dpi = 300)

# -----------------------------
# 8. Figures 2 and 3
# -----------------------------
fig2 <- ggplot(df, aes(x = LnCF)) +
  geom_histogram(bins = 40, fill = col_green, color = "white", alpha = 0.9) +
  labs(
    title = "Figure 2. Distribution of climate-related finance flows",
    subtitle = "Log-transformed climate finance, showing skewness and zero concentration",
    x = "LnCF",
    y = "Frequency"
  ) +
  theme_beautiful()

ggsave(file.path(fig_dir, "Figure2_distribution_LnCF.png"), fig2, width = 9, height = 5.5, dpi = 300)

fig3 <- ggplot(df, aes(x = LnDA)) +
  geom_histogram(bins = 40, fill = col_orange, color = "white", alpha = 0.9) +
  labs(
    title = "Figure 3. Distribution of digital adoption",
    subtitle = "Log-transformed digital adoption across country-year observations",
    x = "LnDA",
    y = "Frequency"
  ) +
  theme_beautiful()

ggsave(file.path(fig_dir, "Figure3_distribution_LnDA.png"), fig3, width = 9, height = 5.5, dpi = 300)

# -----------------------------
# 9. Baseline AI-restricted sample
# -----------------------------
# Dhekra's baseline table includes LnAIR.
# Therefore, this model must use the AI-available restricted sample.
baseline_df <- df %>%
  select(country, year, group, LnCF, LnDA, LnAIR, LnGBI, LnIQ, LnFD, LnGDP, LnPOP) %>%
  drop_na(LnCF, LnDA, LnAIR, LnGBI, LnIQ, LnFD, LnGDP, LnPOP)

write_csv(baseline_df, file.path(out_dir, "baseline_AI_restricted_sample.csv"))

# -----------------------------
# 10. Table 3: Diagnostics
# -----------------------------
baseline_formula <- LnCF ~ LnDA + LnAIR + LnGBI + LnIQ + LnFD + LnGDP + LnPOP

pooled_model <- safe_model(
  plm(
    baseline_formula,
    data = baseline_df,
    index = c("country", "year"),
    model = "pooling"
  )
)

re_model <- safe_model(
  plm(
    baseline_formula,
    data = baseline_df,
    index = c("country", "year"),
    model = "random"
  )
)

fe_model <- safe_model(
  plm(
    baseline_formula,
    data = baseline_df,
    index = c("country", "year"),
    model = "within",
    effect = "twoways"
  )
)

hetero_test <- safe_model(bptest(pooled_model))
serial_test <- safe_model(pbgtest(fe_model))
hausman_test <- safe_model(phtest(fe_model, re_model))

table3 <- tibble(
  Test = c("Heteroscedasticity test", "Serial correlation test", "Hausman test"),
  Statistic = c(
    if (!is.null(hetero_test)) as.numeric(hetero_test$statistic) else NA_real_,
    if (!is.null(serial_test)) as.numeric(serial_test$statistic) else NA_real_,
    if (!is.null(hausman_test)) as.numeric(hausman_test$statistic) else NA_real_
  ),
  `p-value` = c(
    if (!is.null(hetero_test)) hetero_test$p.value else NA_real_,
    if (!is.null(serial_test)) serial_test$p.value else NA_real_,
    if (!is.null(hausman_test)) hausman_test$p.value else NA_real_
  )
) %>%
  mutate(
    Decision = case_when(
      Test == "Heteroscedasticity test" & `p-value` < 0.05 ~ "Reject homoscedasticity; robust standard errors required",
      Test == "Heteroscedasticity test" & `p-value` >= 0.05 ~ "Do not reject homoscedasticity",
      Test == "Serial correlation test" & `p-value` < 0.05 ~ "Serial correlation detected; robust standard errors required",
      Test == "Serial correlation test" & `p-value` >= 0.05 ~ "No evidence of serial correlation",
      Test == "Hausman test" & `p-value` < 0.05 ~ "Fixed effects preferred",
      Test == "Hausman test" & `p-value` >= 0.05 ~ "Random effects preferred",
      TRUE ~ "Test unavailable"
    ),
    Statistic = round(Statistic, 3),
    `p-value` = signif(`p-value`, 3)
  )

write_csv(table3, file.path(tab_dir, "Table3_preliminary_diagnostic_tests.csv"))

if (!is.null(hetero_test)) capture.output(hetero_test, file = file.path(diag_dir, "heteroscedasticity_test.txt"))
if (!is.null(serial_test)) capture.output(serial_test, file = file.path(diag_dir, "serial_correlation_test.txt"))
if (!is.null(hausman_test)) capture.output(hausman_test, file = file.path(diag_dir, "hausman_test.txt"))

# -----------------------------
# 11. Table 4: Correlation matrix and VIF
# -----------------------------
corr_vars <- baseline_df %>%
  select(LnDA, LnAIR, LnGBI, LnIQ, LnFD, LnGDP, LnPOP)

table4_corr <- cor(corr_vars, use = "pairwise.complete.obs") %>%
  round(3)

write.csv(table4_corr, file.path(tab_dir, "Table4_correlation_matrix.csv"), row.names = TRUE)

vif_lm <- lm(baseline_formula, data = baseline_df)

vif_values <- car::vif(vif_lm)

vif_table <- tibble(
  Variable = names(vif_values),
  VIF = as.numeric(vif_values)
) %>%
  mutate(VIF = round(VIF, 3))

write_csv(vif_table, file.path(tab_dir, "Table4_VIF_statistics.csv"))

# -----------------------------
# 12. Table 5: Baseline estimation results
# -----------------------------
ols_lm <- lm(baseline_formula, data = baseline_df)

ols_out <- format_model(ols_lm, "Pooled OLS", robust = FALSE)
re_out <- format_model(re_model, "Random Effects", robust = FALSE)
fe_out <- format_model(fe_model, "Fixed Effects", robust = FALSE)
fe_robust_out <- format_model(fe_model, "FE Robust", robust = TRUE)

table5_long <- bind_rows(ols_out, re_out, fe_out, fe_robust_out)

table5 <- table5_long %>%
  select(model, term, estimate_fmt) %>%
  pivot_wider(names_from = model, values_from = estimate_fmt)


table5_stats <- tibble(
  term = c("Observations", "Number of countries", "R-squared"),
  `Pooled OLS` = as.character(c(
    nobs(ols_lm),
    get_n_country(baseline_df),
    round(get_rsq(ols_lm), 3)
  )),
  `Random Effects` = as.character(c(
    nobs(re_model),
    get_n_country(baseline_df),
    round(get_rsq(re_model), 3)
  )),
  `Fixed Effects` = as.character(c(
    nobs(fe_model),
    get_n_country(baseline_df),
    round(get_rsq(fe_model), 3)
  )),
  `FE Robust` = as.character(c(
    nobs(fe_model),
    get_n_country(baseline_df),
    round(get_rsq(fe_model), 3)
  ))
)

table5_final <- bind_rows(table5, table5_stats)

write_csv(table5_long, file.path(tab_dir, "Table5_baseline_models_long.csv"))
write_csv(table5_final, file.path(tab_dir, "Table5_baseline_estimation_results.csv"))

# -----------------------------
# 13. Table 6: Mediation analysis
# -----------------------------
med1_lm <- lm(
  LnGBI ~ LnDA + LnAIR + LnFD + LnGDP + LnPOP,
  data = baseline_df
)

med2_lm <- lm(
  LnIQ ~ LnDA + LnAIR + LnFD + LnGDP + LnPOP,
  data = baseline_df
)

med3_lm <- lm(
  LnCF ~ LnDA + LnAIR + LnGBI + LnIQ + LnFD + LnGDP + LnPOP,
  data = baseline_df
)

med1_out <- format_model(med1_lm, "LnGBI", robust = TRUE)
med2_out <- format_model(med2_lm, "LnIQ", robust = TRUE)
med3_out <- format_model(med3_lm, "LnCF", robust = TRUE)

table6_long <- bind_rows(med1_out, med2_out, med3_out)

table6 <- table6_long %>%
  select(model, term, estimate_fmt) %>%
  pivot_wider(names_from = model, values_from = estimate_fmt)

table6_stats <- tibble(
  term = c("Observations", "R-squared"),
  LnGBI = as.character(c(nobs(med1_lm), round(get_rsq(med1_lm), 3))),
  LnIQ  = as.character(c(nobs(med2_lm), round(get_rsq(med2_lm), 3))),
  LnCF  = as.character(c(nobs(med3_lm), round(get_rsq(med3_lm), 3)))
)

table6_final <- bind_rows(table6, table6_stats)

write_csv(table6_long, file.path(tab_dir, "Table6_mediation_results_long.csv"))
write_csv(table6_final, file.path(tab_dir, "Table6_mediation_results.csv"))

# -----------------------------
# 14. Group trend figures: Figures 4–7
# -----------------------------
trend_df <- df %>%
  filter(group %in% c("Africa", "China", "Canada")) %>%
  group_by(group, year) %>%
  summarise(
    avg_LnGBI = mean(LnGBI, na.rm = TRUE),
    avg_LnIQ = mean(LnIQ, na.rm = TRUE),
    avg_LnFD = mean(LnFD, na.rm = TRUE),
    avg_LnDA = mean(LnDA, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(trend_df, file.path(tab_dir, "Figures4_to_7_trend_values.csv"))

fig4 <- ggplot(trend_df, aes(x = year, y = avg_LnGBI, color = group)) +
  geom_line(linewidth = 1.25) +
  geom_point(size = 2, alpha = 0.85) +
  scale_color_manual(values = pal_main) +
  labs(
    title = "Figure 4. Average green bond issuance over time",
    subtitle = "Comparison across Africa, China, and Canada",
    x = "Year",
    y = "Average LnGBI",
    color = "Group"
  ) +
  theme_beautiful()

ggsave(file.path(fig_dir, "Figure4_average_green_bond_issuance.png"), fig4, width = 9, height = 5.5, dpi = 300)

fig5 <- ggplot(trend_df, aes(x = year, y = avg_LnIQ, color = group)) +
  geom_line(linewidth = 1.25) +
  geom_point(size = 2, alpha = 0.85) +
  scale_color_manual(values = pal_main) +
  labs(
    title = "Figure 5. Average institutional quality over time",
    subtitle = "Comparison across Africa, China, and Canada",
    x = "Year",
    y = "Average LnIQ",
    color = "Group"
  ) +
  theme_beautiful()

ggsave(file.path(fig_dir, "Figure5_average_institutional_quality.png"), fig5, width = 9, height = 5.5, dpi = 300)

# -----------------------------
# 15. Table 7: Moderation analysis
# -----------------------------
moderation_df <- baseline_df %>%
  mutate(LnDA_LnFD = LnDA * LnFD)

moderation_formula <- LnCF ~ LnDA + LnFD + LnDA_LnFD + LnAIR + LnGBI + LnIQ + LnGDP + LnPOP

moderation_fe <- plm(
  moderation_formula,
  data = moderation_df,
  index = c("country", "year"),
  model = "within",
  effect = "twoways"
)

table7_long <- format_model(moderation_fe, "LnCF", robust = TRUE)

table7 <- table7_long %>%
  select(term, estimate_fmt)

table7_stats <- tibble(
  term = c("Observations", "R-squared"),
  estimate_fmt = as.character(c(
    nobs(moderation_fe),
    round(get_rsq(moderation_fe), 3)
  ))
)

table7_final <- bind_rows(table7, table7_stats)

write_csv(table7_long, file.path(tab_dir, "Table7_moderation_long.csv"))
write_csv(table7_final, file.path(tab_dir, "Table7_moderation_results.csv"))

# Figure 6
fig6 <- ggplot(trend_df, aes(x = year, y = avg_LnFD, color = group)) +
  geom_line(linewidth = 1.25) +
  geom_point(size = 2, alpha = 0.85) +
  scale_color_manual(values = pal_main) +
  labs(
    title = "Figure 6. Average financial depth over time",
    subtitle = "Comparison across Africa, China, and Canada",
    x = "Year",
    y = "Average LnFD",
    color = "Group"
  ) +
  theme_beautiful()

ggsave(file.path(fig_dir, "Figure6_average_financial_depth.png"), fig6, width = 9, height = 5.5, dpi = 300)

# -----------------------------
# 16. Table 8: Full mediated-moderation model
# -----------------------------
full_formula <- LnCF ~ LnDA + LnAIR + LnGBI + LnIQ + LnFD + LnDA_LnFD + LnGDP + LnPOP

full_fe <- plm(
  full_formula,
  data = moderation_df,
  index = c("country", "year"),
  model = "within",
  effect = "twoways"
)

table8_long <- format_model(full_fe, "LnCF", robust = TRUE)

table8 <- table8_long %>%
  select(term, estimate_fmt)

table8_stats <- tibble(
  term = c("Observations", "R-squared"),
  estimate_fmt = as.character(c(
    nobs(full_fe),
    round(get_rsq(full_fe), 3)
  ))
)

table8_final <- bind_rows(table8, table8_stats)

write_csv(table8_long, file.path(tab_dir, "Table8_full_mediated_moderation_long.csv"))
write_csv(table8_final, file.path(tab_dir, "Table8_full_mediated_moderation.csv"))

# Figure 7
fig7 <- ggplot(trend_df, aes(x = year, y = avg_LnDA, color = group)) +
  geom_line(linewidth = 1.25) +
  geom_point(size = 2, alpha = 0.85) +
  scale_color_manual(values = pal_main) +
  labs(
    title = "Figure 7. Average digital adoption over time",
    subtitle = "Comparison across Africa, China, and Canada",
    x = "Year",
    y = "Average LnDA",
    color = "Group"
  ) +
  theme_beautiful()

ggsave(file.path(fig_dir, "Figure7_average_digital_adoption.png"), fig7, width = 9, height = 5.5, dpi = 300)

# -----------------------------
# 17. Table 9: Cross-country comparative results
# -----------------------------
china_df <- baseline_df %>% filter(group == "China")
canada_df <- baseline_df %>% filter(group == "Canada")
africa_df <- baseline_df %>% filter(group == "Africa")

split_formula <- LnCF ~ LnDA + LnAIR + LnGBI + LnIQ + LnFD + LnGDP + LnPOP

run_split_model <- function(data, group_name) {
  
  if (nrow(data) < 10) {
    message(group_name, " skipped: insufficient complete AI-restricted observations.")
    
    return(
      tibble(
        model = group_name,
        term = c("(Intercept)", "LnDA", "LnAIR", "LnGBI", "LnIQ", "LnFD", "LnGDP", "LnPOP"),
        estimate = NA_real_,
        std.error = NA_real_,
        statistic = NA_real_,
        p.value = NA_real_,
        estimate_fmt = "Insufficient data"
      )
    )
  }
  
  m <- lm(split_formula, data = data)
  format_model(m, group_name, robust = TRUE)
}

china_out <- run_split_model(china_df, "China")
canada_out <- run_split_model(canada_df, "Canada")

if (nrow(africa_df) < 20 || dplyr::n_distinct(africa_df$country) < 2) {
  africa_out <- tibble(
    model = "African countries",
    term = c("LnDA", "LnAIR", "LnGBI", "LnIQ", "LnFD", "LnGDP", "LnPOP"),
    estimate = NA_real_,
    std.error = NA_real_,
    statistic = NA_real_,
    p.value = NA_real_,
    estimate_fmt = "Insufficient data"
  )
  africa_model <- NULL
} else {
  africa_model <- plm(
    split_formula,
    data = africa_df,
    index = c("country", "year"),
    model = "within",
    effect = "twoways"
  )
  
  africa_out <- format_model(africa_model, "African countries", robust = TRUE)
}

table9_long <- bind_rows(china_out, canada_out, africa_out)

table9 <- table9_long %>%
  select(model, term, estimate_fmt) %>%
  pivot_wider(names_from = model, values_from = estimate_fmt)

china_r2 <- if (nrow(china_df) >= 10) {
  round(get_rsq(lm(split_formula, data = china_df)), 3)
} else {
  NA
}

canada_r2 <- if (nrow(canada_df) >= 10) {
  round(get_rsq(lm(split_formula, data = canada_df)), 3)
} else {
  NA
}

africa_r2 <- if (!is.null(africa_model)) {
  round(get_rsq(africa_model), 3)
} else {
  NA
}

table9_stats <- tibble(
  term = c("Observations", "R-squared"),
  China = as.character(c(nrow(china_df), china_r2)),
  Canada = as.character(c(nrow(canada_df), canada_r2)),
  `African countries` = as.character(c(nrow(africa_df), africa_r2))
)

table9_final <- bind_rows(table9, table9_stats)

write_csv(table9_long, file.path(tab_dir, "Table9_cross_country_comparative_long.csv"))
write_csv(table9_final, file.path(tab_dir, "Table9_cross_country_comparative.csv"))

# Figure 8
fig8 <- ggplot(
  df %>% filter(group %in% c("Africa", "China", "Canada"), !is.na(LnDA)),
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
  theme_beautiful() +
  theme(legend.position = "none")

ggsave(file.path(fig_dir, "Figure8_distribution_digital_adoption_by_group.png"), fig8, width = 8, height = 5.5, dpi = 300)

# -----------------------------
# 18. Table 10: Robustness checks
# -----------------------------
baseline_fe <- fe_model
baseline_fe_out <- format_model(baseline_fe, "Baseline FE", robust = FALSE)
baseline_fe_robust_out <- format_model(baseline_fe, "FE Robust", robust = TRUE)

lagged_df <- df %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    L1_LnDA = lag(LnDA, 1),
    L1_LnAIR = lag(LnAIR, 1),
    L1_LnGBI = lag(LnGBI, 1),
    L1_LnIQ = lag(LnIQ, 1),
    L1_LnFD = lag(LnFD, 1),
    L1_LnGDP = lag(LnGDP, 1),
    L1_LnPOP = lag(LnPOP, 1)
  ) %>%
  ungroup() %>%
  select(country, year, LnCF, L1_LnDA, L1_LnAIR, L1_LnGBI, L1_LnIQ, L1_LnFD, L1_LnGDP, L1_LnPOP) %>%
  drop_na()

lagged_model <- plm(
  LnCF ~ L1_LnDA + L1_LnAIR + L1_LnGBI + L1_LnIQ + L1_LnFD + L1_LnGDP + L1_LnPOP,
  data = lagged_df,
  index = c("country", "year"),
  model = "within",
  effect = "twoways"
)

lagged_out <- format_model(lagged_model, "Lagged IVs", robust = TRUE)

reduced_df <- baseline_df %>%
  filter(year >= 2016)

reduced_model <- plm(
  baseline_formula,
  data = reduced_df,
  index = c("country", "year"),
  model = "within",
  effect = "twoways"
)

reduced_out <- format_model(reduced_model, "Reduced sample", robust = TRUE)

table10_long <- bind_rows(
  baseline_fe_out,
  baseline_fe_robust_out,
  lagged_out,
  reduced_out
)

table10 <- table10_long %>%
  select(model, term, estimate_fmt) %>%
  pivot_wider(names_from = model, values_from = estimate_fmt)

table10_stats <- tibble(
  term = c("Observations", "R-squared"),
  `Baseline FE` = as.character(c(nobs(baseline_fe), round(get_rsq(baseline_fe), 3))),
  `FE Robust` = as.character(c(nobs(baseline_fe), round(get_rsq(baseline_fe), 3))),
  `Lagged IVs` = as.character(c(nobs(lagged_model), round(get_rsq(lagged_model), 3))),
  `Reduced sample` = as.character(c(nobs(reduced_model), round(get_rsq(reduced_model), 3)))
)

table10_final <- bind_rows(table10, table10_stats)

write_csv(table10_long, file.path(tab_dir, "Table10_robustness_long.csv"))
write_csv(table10_final, file.path(tab_dir, "Table10_robustness_checks.csv"))

# -----------------------------
# 19. Notes file
# -----------------------------
notes <- c(
  "Dhekra Section 4 results package",
  "================================",
  "",
  paste0("Full dataset observations: ", nrow(df)),
  paste0("Full dataset countries: ", n_distinct(df$country)),
  paste0("AI-restricted baseline observations: ", nrow(baseline_df)),
  paste0("AI-restricted baseline countries: ", n_distinct(baseline_df$country)),
  "",
  "Important methodological note:",
  "Because Dhekra's requested baseline Table 5 includes LnAIR, the baseline estimation is AI-restricted.",
  "This may produce different values from earlier full-sample FE models that did not include AI readiness.",
  "Therefore, Tables 5–10 should be interpreted as AI-inclusive restricted-sample results.",
  "",
  "The previous validated full-sample outputs remain valid and should not be overwritten.",
  "This script creates a separate folder only:",
  "results/dhekra_section4_beautiful/",
  "",
  "Tables 2–10 are saved in:",
  "results/dhekra_section4_beautiful/tables/",
  "",
  "Figures 1–8 are saved in:",
  "results/dhekra_section4_beautiful/figures/",
  "",
  "Diagnostics are saved in:",
  "results/dhekra_section4_beautiful/diagnostics/"
)

writeLines(notes, file.path(notes_dir, "README_section4_outputs.txt"))

# -----------------------------
# 20. Console output
# -----------------------------
cat("\n============================================================\n")
cat("Dhekra Section 4 BEAUTIFUL package completed.\n")
cat("Output folder:\n", out_dir, "\n\n")
cat("Tables saved to:\n", tab_dir, "\n\n")
cat("Figures saved to:\n", fig_dir, "\n\n")
cat("Diagnostics saved to:\n", diag_dir, "\n\n")
cat("Full dataset rows:", nrow(df), "\n")
cat("Full dataset countries:", n_distinct(df$country), "\n")
cat("AI-restricted baseline rows:", nrow(baseline_df), "\n")
cat("AI-restricted baseline countries:", n_distinct(baseline_df$country), "\n")
cat("============================================================\n")