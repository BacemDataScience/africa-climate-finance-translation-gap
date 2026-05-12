library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)
library(forcats)

panel_final <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv",
  show_col_types = FALSE
)

dir.create("D:/Papers/2026/Dhekra/results/comparative", showWarnings = FALSE, recursive = TRUE)
dir.create("D:/Papers/2026/Dhekra/results/comparative/plots", showWarnings = FALSE, recursive = TRUE)
dir.create("D:/Papers/2026/Dhekra/results/comparative/tables", showWarnings = FALSE, recursive = TRUE)

country_summary <- panel_final %>%
  group_by(country, sample_group) %>%
  summarise(
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_ln_green_bond_usd = mean(ln_green_bond_usd, na.rm = TRUE),
    avg_ln_fin_depth = mean(ln_fin_depth, na.rm = TRUE),
    avg_ln_gdp_pc = mean(ln_gdp_pc, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  country_summary,
  "D:/Papers/2026/Dhekra/results/comparative/tables/country_level_summary.csv"
)

# 1. Top 30 countries by climate finance
top30_cf <- country_summary %>%
  slice_max(avg_ln_climate_finance, n = 30)

p_top30_cf <- ggplot(top30_cf, aes(x = fct_reorder(country, avg_ln_climate_finance), y = avg_ln_climate_finance, fill = sample_group)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 30 Countries by Average Climate Finance",
    x = "Country",
    y = "Average log(1 + climate finance)",
    fill = "Group"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/comparative/plots/top30_countries_climate_finance.png",
  p_top30_cf, width = 11, height = 9, dpi = 300
)

# 2. Digital vs climate finance, country averages
p_country_scatter <- ggplot(
  country_summary,
  aes(x = avg_digital_adoption, y = avg_ln_climate_finance, shape = sample_group, size = avg_ln_gdp_pc)
) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Country-Level Averages: Digital Adoption and Climate Finance",
    x = "Average digital adoption",
    y = "Average log(1 + climate finance)",
    shape = "Group",
    size = "Avg log GDP per capita"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/comparative/plots/country_level_scatter_digital_climate.png",
  p_country_scatter, width = 10, height = 7, dpi = 300
)

# 3. Financial depth vs climate finance
p_country_fin <- ggplot(
  country_summary,
  aes(x = avg_ln_fin_depth, y = avg_ln_climate_finance, shape = sample_group, size = avg_ln_gdp_pc)
) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Country-Level Averages: Financial Depth and Climate Finance",
    x = "Average log(1 + financial depth)",
    y = "Average log(1 + climate finance)",
    shape = "Group",
    size = "Avg log GDP per capita"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/comparative/plots/country_level_scatter_fin_climate.png",
  p_country_fin, width = 10, height = 7, dpi = 300
)

cat("Comparative country-level plots created successfully.\n")