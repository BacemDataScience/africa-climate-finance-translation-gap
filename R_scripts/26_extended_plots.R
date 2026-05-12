library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)
library(forcats)
library(scales)

panel_final <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv",
  show_col_types = FALSE
)

dir.create("D:/Papers/2026/Dhekra/results/plots", showWarnings = FALSE, recursive = TRUE)

# -----------------------------
# 1. Sample composition
# -----------------------------
group_counts <- panel_final %>%
  count(sample_group)

p_bar_group <- ggplot(group_counts, aes(x = sample_group, y = n)) +
  geom_col() +
  labs(
    title = "Sample Composition by Group",
    x = "Group",
    y = "Number of observations"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/sample_composition_bar.png",
  p_bar_group, width = 8, height = 5, dpi = 300
)

p_pie_group <- ggplot(group_counts, aes(x = "", y = n, fill = sample_group)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  labs(
    title = "Sample Composition by Group",
    fill = "Group"
  ) +
  theme_void()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/sample_composition_pie.png",
  p_pie_group, width = 7, height = 7, dpi = 300
)

# -----------------------------
# 2. Trends by group
# -----------------------------
trend_data <- panel_final %>%
  filter(sample_group %in% c("Africa", "China", "Canada")) %>%
  group_by(sample_group, year) %>%
  summarise(
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_ln_green_bond_usd = mean(ln_green_bond_usd, na.rm = TRUE),
    avg_ln_fin_depth = mean(ln_fin_depth, na.rm = TRUE),
    .groups = "drop"
  )

plot_line <- function(data, yvar, title, ylab, filename) {
  p <- ggplot(data, aes(x = year, y = .data[[yvar]], linetype = sample_group)) +
    geom_line(linewidth = 1) +
    labs(title = title, x = "Year", y = ylab, linetype = "Group") +
    theme_minimal()
  ggsave(filename, p, width = 8, height = 5, dpi = 300)
}

plot_line(
  trend_data, "avg_ln_climate_finance",
  "Average Climate Finance Over Time",
  "Average log(1 + climate finance)",
  "D:/Papers/2026/Dhekra/results/plots/trend_climate_finance.png"
)

plot_line(
  trend_data, "avg_digital_adoption",
  "Average Digital Adoption Over Time",
  "Average digital adoption",
  "D:/Papers/2026/Dhekra/results/plots/trend_digital_adoption.png"
)

plot_line(
  trend_data, "avg_institutional_quality",
  "Average Institutional Quality Over Time",
  "Average institutional quality",
  "D:/Papers/2026/Dhekra/results/plots/trend_institutional_quality.png"
)

plot_line(
  trend_data, "avg_ln_green_bond_usd",
  "Average Green Bond Issuance Over Time",
  "Average log(1 + green bond issuance)",
  "D:/Papers/2026/Dhekra/results/plots/trend_green_bonds.png"
)

plot_line(
  trend_data, "avg_ln_fin_depth",
  "Average Financial Depth Over Time",
  "Average log(1 + financial depth)",
  "D:/Papers/2026/Dhekra/results/plots/trend_fin_depth.png"
)

# -----------------------------
# 3. Boxplots by group
# -----------------------------
box_data <- panel_final %>%
  filter(sample_group %in% c("Africa", "China", "Canada"))

p_box_cf <- ggplot(box_data, aes(x = sample_group, y = ln_climate_finance)) +
  geom_boxplot() +
  labs(
    title = "Climate Finance Distribution by Group",
    x = "Group",
    y = "log(1 + climate finance)"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/boxplot_climate_finance.png",
  p_box_cf, width = 8, height = 5, dpi = 300
)

p_box_digital <- ggplot(box_data, aes(x = sample_group, y = digital_adoption)) +
  geom_boxplot() +
  labs(
    title = "Digital Adoption Distribution by Group",
    x = "Group",
    y = "Digital adoption"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/boxplot_digital_adoption.png",
  p_box_digital, width = 8, height = 5, dpi = 300
)

# -----------------------------
# 4. Histograms
# -----------------------------
p_hist_cf <- ggplot(panel_final, aes(x = ln_climate_finance)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of Climate Finance",
    x = "log(1 + climate finance)",
    y = "Count"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/hist_climate_finance.png",
  p_hist_cf, width = 8, height = 5, dpi = 300
)

p_hist_digital <- ggplot(panel_final, aes(x = digital_adoption)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of Digital Adoption",
    x = "Digital adoption",
    y = "Count"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/hist_digital_adoption.png",
  p_hist_digital, width = 8, height = 5, dpi = 300
)

# -----------------------------
# 5. Scatter plots
# -----------------------------
scatter_data <- panel_final %>%
  filter(sample_group %in% c("Africa", "China", "Canada"))

p_scatter_digital <- ggplot(scatter_data, aes(x = digital_adoption, y = ln_climate_finance)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Digital Adoption and Climate Finance",
    x = "Digital adoption",
    y = "log(1 + climate finance)"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/scatter_digital_vs_climate.png",
  p_scatter_digital, width = 8, height = 5, dpi = 300
)

p_scatter_fin <- ggplot(scatter_data, aes(x = ln_fin_depth, y = ln_climate_finance)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Financial Depth and Climate Finance",
    x = "log(1 + financial depth)",
    y = "log(1 + climate finance)"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/scatter_fin_depth_vs_climate.png",
  p_scatter_fin, width = 8, height = 5, dpi = 300
)

# -----------------------------
# 6. Coverage / missingness
# -----------------------------
coverage_df <- tibble(
  variable = c(
    "digital_adoption", "institutional_quality", "ai_readiness_index",
    "green_bond_usd", "climate_finance", "fin_depth",
    "gdp_pc", "population", "trade_pct_gdp", "co2"
  ),
  pct_nonmissing = c(
    mean(!is.na(panel_final$digital_adoption)) * 100,
    mean(!is.na(panel_final$institutional_quality)) * 100,
    mean(!is.na(panel_final$ai_readiness_index)) * 100,
    mean(!is.na(panel_final$green_bond_usd)) * 100,
    mean(!is.na(panel_final$climate_finance)) * 100,
    mean(!is.na(panel_final$fin_depth)) * 100,
    mean(!is.na(panel_final$gdp_pc)) * 100,
    mean(!is.na(panel_final$population)) * 100,
    mean(!is.na(panel_final$trade_pct_gdp)) * 100,
    mean(!is.na(panel_final$co2)) * 100
  )
)

p_coverage <- ggplot(coverage_df, aes(x = fct_reorder(variable, pct_nonmissing), y = pct_nonmissing)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Data Coverage by Variable",
    x = "Variable",
    y = "Percent non-missing"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/data_coverage_bar.png",
  p_coverage, width = 8, height = 6, dpi = 300
)

# -----------------------------
# 7. Top African countries
# -----------------------------
africa_means <- panel_final %>%
  filter(sample_group == "Africa") %>%
  group_by(country) %>%
  summarise(
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    .groups = "drop"
  )

top_cf <- africa_means %>%
  slice_max(avg_ln_climate_finance, n = 15)

p_top_cf <- ggplot(top_cf, aes(x = fct_reorder(country, avg_ln_climate_finance), y = avg_ln_climate_finance)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 15 African Countries by Average Climate Finance",
    x = "Country",
    y = "Average log(1 + climate finance)"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/top15_africa_climate_finance.png",
  p_top_cf, width = 8, height = 6, dpi = 300
)

top_digital <- africa_means %>%
  slice_max(avg_digital_adoption, n = 15)

p_top_digital <- ggplot(top_digital, aes(x = fct_reorder(country, avg_digital_adoption), y = avg_digital_adoption)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 15 African Countries by Average Digital Adoption",
    x = "Country",
    y = "Average digital adoption"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/top15_africa_digital_adoption.png",
  p_top_digital, width = 8, height = 6, dpi = 300
)

# -----------------------------
# 8. Zero shares over time
# -----------------------------
zero_data <- panel_final %>%
  group_by(year) %>%
  summarise(
    pct_zero_green_bonds = mean(green_bond_usd == 0, na.rm = TRUE) * 100,
    pct_zero_climate_finance = mean(climate_finance == 0, na.rm = TRUE) * 100,
    .groups = "drop"
  )

p_zero_gb <- ggplot(zero_data, aes(x = year, y = pct_zero_green_bonds)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Share of Zero Green Bond Issuance Over Time",
    x = "Year",
    y = "Percent of observations with zero green bonds"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/zero_green_bonds_over_time.png",
  p_zero_gb, width = 8, height = 5, dpi = 300
)

p_zero_cf <- ggplot(zero_data, aes(x = year, y = pct_zero_climate_finance)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Share of Zero Climate Finance Over Time",
    x = "Year",
    y = "Percent of observations with zero climate finance"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plots/zero_climate_finance_over_time.png",
  p_zero_cf, width = 8, height = 5, dpi = 300
)

# Save supporting tables
write_csv(group_counts, "D:/Papers/2026/Dhekra/results/group_counts.csv")
write_csv(trend_data, "D:/Papers/2026/Dhekra/results/trend_data.csv")
write_csv(coverage_df, "D:/Papers/2026/Dhekra/results/coverage_plot_data.csv")
write_csv(africa_means, "D:/Papers/2026/Dhekra/results/africa_country_means.csv")
write_csv(zero_data, "D:/Papers/2026/Dhekra/results/zero_shares_over_time.csv")

cat("Extended plots created successfully.\n")