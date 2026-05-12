# ============================================================
# 29_innovation_master.R
# Clean master script for descriptive analysis, clustering,
# heterogeneity, FE/RE models, and diagnostics
# ============================================================

# -----------------------------
# 0. Packages
# -----------------------------
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(forcats)
library(scales)
library(plm)
library(lmtest)
library(sandwich)
library(broom)
library(psych)
library(cluster)
library(ggrepel)
library(viridis)

# -----------------------------
# 1. Paths and folders
# -----------------------------
base_dir <- "D:/Papers/2026/Dhekra"
results_dir <- file.path(base_dir, "results")
plots_dir <- file.path(results_dir, "plots_master")
tables_dir <- file.path(results_dir, "tables_master")
models_dir <- file.path(results_dir, "models_master")
africa_dir <- file.path(results_dir, "africa_master")
innovations_dir <- file.path(results_dir, "innovations")

dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(plots_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(tables_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(models_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(africa_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(innovations_dir, showWarnings = FALSE, recursive = TRUE)

# -----------------------------
# 2. Load data
# -----------------------------
panel_final <- read_csv(
  file.path(base_dir, "data_processed", "panel_final.csv"),
  show_col_types = FALSE
)

# -----------------------------
# 3. Prepare data
# -----------------------------
panel_final <- panel_final %>%
  mutate(
    gb_dummy = if_else(green_bond_usd > 0, 1, 0),
    cf_dummy = if_else(climate_finance > 0, 1, 0),
    china_dummy = if_else(sample_group == "China", 1, 0),
    canada_dummy = if_else(sample_group == "Canada", 1, 0),
    africa_dummy = if_else(sample_group == "Africa", 1, 0),
    post_paris = if_else(year >= 2016, 1, 0),
    post_2015 = if_else(year >= 2015, 1, 0)
  ) %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    digital_adoption_lag = lag(digital_adoption, 1),
    institutional_quality_lag = lag(institutional_quality, 1),
    ln_green_bond_usd_lag = lag(ln_green_bond_usd, 1),
    ln_fin_depth_lag = lag(ln_fin_depth, 1),
    ln_gdp_pc_lag = lag(ln_gdp_pc, 1),
    ln_population_lag = lag(ln_population, 1),
    ln_trade_pct_gdp_lag = lag(ln_trade_pct_gdp, 1),
    ln_co2_lag = lag(ln_co2, 1),
    
    mean_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    mean_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    mean_ln_fin_depth = mean(ln_fin_depth, na.rm = TRUE),
    mean_ln_gdp_pc = mean(ln_gdp_pc, na.rm = TRUE),
    
    wd_digital_adoption = digital_adoption - mean_digital_adoption,
    wd_institutional_quality = institutional_quality - mean_institutional_quality,
    wd_ln_fin_depth = ln_fin_depth - mean_ln_fin_depth,
    wd_ln_gdp_pc = ln_gdp_pc - mean_ln_gdp_pc
  ) %>%
  ungroup()

africa <- panel_final %>%
  filter(sample_group == "Africa")

core_sample <- panel_final %>%
  filter(sample_group %in% c("Africa", "China", "Canada"))

# -----------------------------
# 4. Missingness and coverage
# -----------------------------
missing_summary <- tibble(
  variable = names(panel_final),
  n_missing = sapply(panel_final, function(x) sum(is.na(x))),
  pct_missing = sapply(panel_final, function(x) mean(is.na(x)) * 100)
)

write_csv(
  missing_summary,
  file.path(tables_dir, "missing_summary.csv")
)

coverage_summary <- panel_final %>%
  group_by(sample_group) %>%
  summarise(
    n_obs = n(),
    n_countries = n_distinct(country),
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    pct_digital_nonmissing = mean(!is.na(digital_adoption)) * 100,
    pct_ai_nonmissing = mean(!is.na(ai_readiness_index)) * 100,
    pct_iq_nonmissing = mean(!is.na(institutional_quality)) * 100,
    pct_fin_depth_nonmissing = mean(!is.na(fin_depth)) * 100,
    pct_trade_nonmissing = mean(!is.na(trade_pct_gdp)) * 100,
    pct_co2_nonmissing = mean(!is.na(co2)) * 100,
    pct_green_bond_positive = mean(green_bond_usd > 0, na.rm = TRUE) * 100,
    pct_climate_finance_positive = mean(climate_finance > 0, na.rm = TRUE) * 100,
    .groups = "drop"
  )

write_csv(
  coverage_summary,
  file.path(tables_dir, "coverage_summary.csv")
)

# Missingness plot
missing_data_plot <- ggplot(
  missing_summary,
  aes(x = fct_reorder(variable, pct_missing), y = pct_missing)
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Missing Data Percentage",
    x = "Variable",
    y = "Missing Percentage"
  )

ggsave(
  file.path(plots_dir, "missing_data_plot.png"),
  plot = missing_data_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# -----------------------------
# 5. Descriptive statistics
# -----------------------------
desc_data <- panel_final %>%
  select(
    ln_climate_finance,
    climate_finance,
    digital_adoption,
    ai_readiness_index,
    institutional_quality,
    green_bond_usd,
    ln_green_bond_usd,
    fin_depth,
    ln_fin_depth,
    gdp_pc,
    ln_gdp_pc,
    population,
    ln_population,
    trade_pct_gdp,
    ln_trade_pct_gdp,
    co2,
    ln_co2
  )

desc_stats <- psych::describe(desc_data)

write_csv(
  as.data.frame(desc_stats),
  file.path(tables_dir, "descriptive_statistics.csv")
)

desc_by_group <- panel_final %>%
  group_by(sample_group) %>%
  summarise(
    n = n(),
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_ai_readiness = mean(ai_readiness_index, na.rm = TRUE),
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_ln_green_bond_usd = mean(ln_green_bond_usd, na.rm = TRUE),
    avg_ln_fin_depth = mean(ln_fin_depth, na.rm = TRUE),
    avg_ln_gdp_pc = mean(ln_gdp_pc, na.rm = TRUE),
    avg_ln_population = mean(ln_population, na.rm = TRUE),
    avg_ln_trade_pct_gdp = mean(ln_trade_pct_gdp, na.rm = TRUE),
    avg_ln_co2 = mean(ln_co2, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  desc_by_group,
  file.path(tables_dir, "descriptive_by_group.csv")
)

# -----------------------------
# 6. Trend analysis
# -----------------------------
trend_data <- core_sample %>%
  group_by(sample_group, year) %>%
  summarise(
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_ln_green_bond_usd = mean(ln_green_bond_usd, na.rm = TRUE),
    avg_ln_fin_depth = mean(ln_fin_depth, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  trend_data,
  file.path(tables_dir, "trend_data.csv")
)

p_event_trends <- ggplot(
  trend_data,
  aes(x = year, y = avg_ln_climate_finance, color = sample_group)
) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = 2015, linetype = "dashed") +
  labs(
    title = "Post-Paris Agreement Trend in Climate Finance",
    x = "Year",
    y = "Average log(1 + climate finance)"
  ) +
  theme_minimal()

ggsave(
  file.path(plots_dir, "post_paris_event_trend.png"),
  plot = p_event_trends,
  width = 8,
  height = 6,
  dpi = 300
)

# -----------------------------
# 7. Africa-only clustering
# -----------------------------
africa_avg_data <- africa %>%
  group_by(country) %>%
  summarise(
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_ln_fin_depth = mean(ln_fin_depth, na.rm = TRUE),
    avg_ln_gdp_pc = mean(ln_gdp_pc, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  drop_na()

write_csv(
  africa_avg_data,
  file.path(africa_dir, "africa_avg_data.csv")
)

africa_cluster_data <- africa_avg_data %>%
  select(
    avg_ln_climate_finance,
    avg_digital_adoption,
    avg_institutional_quality,
    avg_ln_fin_depth,
    avg_ln_gdp_pc
  )

scaled_africa_cluster_data <- scale(africa_cluster_data)

set.seed(42)
kmeans_result <- kmeans(scaled_africa_cluster_data, centers = 3, nstart = 50)

africa_avg_data <- africa_avg_data %>%
  mutate(cluster = factor(kmeans_result$cluster))

write_csv(
  africa_avg_data,
  file.path(africa_dir, "africa_clustered_results.csv")
)

p_cluster <- ggplot(
  africa_avg_data,
  aes(
    x = avg_ln_gdp_pc,
    y = avg_ln_climate_finance,
    color = cluster,
    label = country
  )
) +
  geom_point(size = 3) +
  geom_text_repel(size = 3, max.overlaps = 15) +
  labs(
    title = "K-means Clustering of African Countries",
    x = "Average log(GDP per capita)",
    y = "Average log(Climate Finance)",
    color = "Cluster"
  ) +
  theme_minimal()

ggsave(
  file.path(africa_dir, "africa_clusters_plot.png"),
  plot = p_cluster,
  width = 9,
  height = 7,
  dpi = 300
)

# -----------------------------
# 8. Heterogeneity & Sub-sample Analysis
# -----------------------------

# Post-Paris analysis: focus on post-2015 period
post_paris_data <- panel_final %>%
  filter(year > 2015)

# China subset
china_data <- panel_final %>%
  filter(sample_group == "China")

# Canada subset
canada_data <- panel_final %>%
  filter(sample_group == "Canada")

# Africa subset
africa_data <- panel_final %>%
  filter(sample_group == "Africa")

# Grouped summaries
summary_post_paris <- post_paris_data %>%
  group_by(country) %>%
  summarise(
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    .groups = "drop"
  )

summary_china <- china_data %>%
  group_by(country) %>%
  summarise(
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    .groups = "drop"
  )

summary_canada <- canada_data %>%
  group_by(country) %>%
  summarise(
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    .groups = "drop"
  )

summary_africa <- africa_data %>%
  group_by(country) %>%
  summarise(
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    .groups = "drop"
  )

# Save summary tables
write_csv(summary_post_paris, file.path(tables_dir, "summary_post_paris.csv"))
write_csv(summary_china, file.path(tables_dir, "summary_china.csv"))
write_csv(summary_canada, file.path(tables_dir, "summary_canada.csv"))
write_csv(summary_africa, file.path(tables_dir, "summary_africa.csv"))

# Clean plotting data
summary_post_paris_plot <- summary_post_paris %>%
  filter(!is.na(country), !is.na(avg_digital_adoption))

summary_china_plot <- summary_china %>%
  filter(!is.na(country), !is.na(avg_digital_adoption))

summary_canada_plot <- summary_canada %>%
  filter(!is.na(country), !is.na(avg_digital_adoption))

summary_africa_plot <- summary_africa %>%
  filter(!is.na(country), !is.na(avg_digital_adoption))

# Plot for post-Paris
p_post_paris <- ggplot(
  summary_post_paris_plot,
  aes(x = reorder(country, avg_digital_adoption), y = avg_digital_adoption)
) +
  geom_col(fill = "tomato") +
  coord_flip() +
  labs(
    title = "Digital Adoption Post-Paris (2016 onwards)",
    x = "Country",
    y = "Average Digital Adoption"
  ) +
  theme_minimal()

# Plot for China
p_china <- ggplot(
  summary_china_plot,
  aes(x = reorder(country, avg_digital_adoption), y = avg_digital_adoption)
) +
  geom_col(fill = "red3") +
  coord_flip() +
  labs(
    title = "Digital Adoption in China",
    x = "Country",
    y = "Average Digital Adoption"
  ) +
  theme_minimal()

# Plot for Canada
p_canada <- ggplot(
  summary_canada_plot,
  aes(x = reorder(country, avg_digital_adoption), y = avg_digital_adoption)
) +
  geom_col(fill = "firebrick") +
  coord_flip() +
  labs(
    title = "Digital Adoption in Canada",
    x = "Country",
    y = "Average Digital Adoption"
  ) +
  theme_minimal()

# Plot for Africa
p_africa <- ggplot(
  summary_africa_plot,
  aes(x = reorder(country, avg_digital_adoption), y = avg_digital_adoption)
) +
  geom_col(fill = "darkorange") +
  coord_flip() +
  labs(
    title = "Digital Adoption in Africa",
    x = "Country",
    y = "Average Digital Adoption"
  ) +
  theme_minimal()

# Save plots
ggsave(
  file.path(plots_dir, "digital_adoption_post_paris.png"),
  plot = p_post_paris,
  width = 10,
  height = 7,
  dpi = 300
)

ggsave(
  file.path(plots_dir, "digital_adoption_china.png"),
  plot = p_china,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  file.path(plots_dir, "digital_adoption_canada.png"),
  plot = p_canada,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  file.path(plots_dir, "digital_adoption_africa.png"),
  plot = p_africa,
  width = 12,
  height = 10,
  dpi = 300
)

# Print summaries
print(summary_post_paris)
print(summary_china)
print(summary_canada)
print(summary_africa)
# -----------------------------
# 9. Regression analysis
# -----------------------------
model_data <- panel_final %>%
  select(
    country, year, ln_climate_finance, digital_adoption, institutional_quality,
    ln_gdp_pc, ln_population, ln_trade_pct_gdp, ln_co2
  ) %>%
  drop_na(
    ln_climate_finance, digital_adoption, institutional_quality,
    ln_gdp_pc, ln_population, ln_trade_pct_gdp, ln_co2
  )

pdata <- pdata.frame(model_data, index = c("country", "year"))

fe_model <- plm(
  ln_climate_finance ~ digital_adoption + institutional_quality +
    ln_gdp_pc + ln_population + ln_trade_pct_gdp + ln_co2,
  data = pdata,
  model = "within",
  effect = "twoways"
)

re_model <- plm(
  ln_climate_finance ~ digital_adoption + institutional_quality +
    ln_gdp_pc + ln_population + ln_trade_pct_gdp + ln_co2,
  data = pdata,
  model = "random"
)

robust_fe <- coeftest(fe_model, vcov = vcovHC(fe_model, type = "HC1", cluster = "group"))
robust_re <- coeftest(re_model, vcov = vcovHC(re_model, type = "HC1", cluster = "group"))

write_csv(broom::tidy(robust_fe), file.path(models_dir, "robust_fe.csv"))
write_csv(broom::tidy(robust_re), file.path(models_dir, "robust_re.csv"))

# -----------------------------
# 10. Model diagnostics
# -----------------------------
extract_rsq <- function(model) {
  rs <- summary(model)$r.squared
  if (is.null(rs)) return(NA_real_)
  if ("rsq" %in% names(rs)) return(unname(rs["rsq"]))
  return(as.numeric(rs[1]))
}

extract_nobs <- function(model) {
  out <- tryCatch(nobs(model), error = function(e) NA_integer_)
  as.integer(out)
}

model_diagnostics <- tibble(
  model_name = c("FE Model", "RE Model"),
  r_squared = c(
    extract_rsq(fe_model),
    extract_rsq(re_model)
  ),
  n_obs = c(
    extract_nobs(fe_model),
    extract_nobs(re_model)
  )
)

write_csv(
  model_diagnostics,
  file.path(tables_dir, "model_diagnostics.csv")
)

hausman_test <- phtest(fe_model, re_model)
capture.output(
  hausman_test,
  file = file.path(models_dir, "hausman_test.txt")
)

# -----------------------------
# 11. Final console output
# -----------------------------
cat("\n================= Final Output =================\n")
print(dim(panel_final))
print(panel_final %>% count(sample_group))
print(coverage_summary)

cat("\n================= Model Diagnostics =================\n")
print(model_diagnostics)

cat("\n================= Hausman Test =================\n")
print(hausman_test)

cat("\nMaster script completed successfully.\n")