library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)
library(forcats)
library(scales)
library(stringr)

panel_final <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv",
  show_col_types = FALSE
)

dir.create("D:/Papers/2026/Dhekra/results/africa_only", showWarnings = FALSE, recursive = TRUE)
dir.create("D:/Papers/2026/Dhekra/results/africa_only/plots", showWarnings = FALSE, recursive = TRUE)
dir.create("D:/Papers/2026/Dhekra/results/africa_only/tables", showWarnings = FALSE, recursive = TRUE)

africa <- panel_final %>%
  filter(sample_group == "Africa")

# -----------------------------
# 1. Country summary table
# -----------------------------
africa_country_summary <- africa %>%
  group_by(country) %>%
  summarise(
    n_obs = n(),
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE),
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    avg_climate_finance = mean(climate_finance, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_ln_green_bond_usd = mean(ln_green_bond_usd, na.rm = TRUE),
    avg_ln_fin_depth = mean(ln_fin_depth, na.rm = TRUE),
    avg_ln_gdp_pc = mean(ln_gdp_pc, na.rm = TRUE),
    avg_ln_population = mean(ln_population, na.rm = TRUE),
    pct_zero_climate_finance = mean(climate_finance == 0, na.rm = TRUE) * 100,
    pct_zero_green_bonds = mean(green_bond_usd == 0, na.rm = TRUE) * 100,
    pct_ai_available = mean(!is.na(ai_readiness_index)) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(avg_ln_climate_finance))

write_csv(
  africa_country_summary,
  "D:/Papers/2026/Dhekra/results/africa_only/tables/africa_country_summary.csv"
)

# -----------------------------
# 2. Top climate-finance countries
# -----------------------------
top_cf <- africa_country_summary %>%
  slice_max(avg_ln_climate_finance, n = 20)

p_top_cf <- ggplot(top_cf, aes(x = fct_reorder(country, avg_ln_climate_finance), y = avg_ln_climate_finance)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 20 African Countries by Average Climate Finance",
    x = "Country",
    y = "Average log(1 + climate finance)"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/top20_africa_climate_finance.png",
  p_top_cf, width = 9, height = 7, dpi = 300
)

# -----------------------------
# 3. Top digital-adoption countries
# -----------------------------
top_digital <- africa_country_summary %>%
  slice_max(avg_digital_adoption, n = 20)

p_top_digital <- ggplot(top_digital, aes(x = fct_reorder(country, avg_digital_adoption), y = avg_digital_adoption)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 20 African Countries by Average Digital Adoption",
    x = "Country",
    y = "Average digital adoption"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/top20_africa_digital_adoption.png",
  p_top_digital, width = 9, height = 7, dpi = 300
)

# -----------------------------
# 4. Top institutional-quality countries
# -----------------------------
top_iq <- africa_country_summary %>%
  filter(!is.na(avg_institutional_quality)) %>%
  slice_max(avg_institutional_quality, n = 20)

p_top_iq <- ggplot(top_iq, aes(x = fct_reorder(country, avg_institutional_quality), y = avg_institutional_quality)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 20 African Countries by Average Institutional Quality",
    x = "Country",
    y = "Average institutional quality"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/top20_africa_institutional_quality.png",
  p_top_iq, width = 9, height = 7, dpi = 300
)

# -----------------------------
# 5. Country trajectories for selected top climate-finance countries
# -----------------------------
top10_cf_names <- africa_country_summary %>%
  slice_max(avg_ln_climate_finance, n = 10) %>%
  pull(country)

africa_top10_cf <- africa %>%
  filter(country %in% top10_cf_names) %>%
  group_by(country, year) %>%
  summarise(
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    .groups = "drop"
  )

p_cf_traj <- ggplot(africa_top10_cf, aes(x = year, y = avg_ln_climate_finance, color = country)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Climate Finance Trajectories: Top 10 African Countries",
    x = "Year",
    y = "Average log(1 + climate finance)",
    color = "Country"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/top10_africa_climate_finance_trajectories.png",
  p_cf_traj, width = 10, height = 6, dpi = 300
)

# -----------------------------
# 6. Country trajectories for selected top digital countries
# -----------------------------
top10_digital_names <- africa_country_summary %>%
  slice_max(avg_digital_adoption, n = 10) %>%
  pull(country)

africa_top10_digital <- africa %>%
  filter(country %in% top10_digital_names) %>%
  group_by(country, year) %>%
  summarise(
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    .groups = "drop"
  )

p_digital_traj <- ggplot(africa_top10_digital, aes(x = year, y = avg_digital_adoption, color = country)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Digital Adoption Trajectories: Top 10 African Countries",
    x = "Year",
    y = "Average digital adoption",
    color = "Country"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/top10_africa_digital_trajectories.png",
  p_digital_traj, width = 10, height = 6, dpi = 300
)

# -----------------------------
# 7. Scatter: digital adoption vs climate finance by country average
# -----------------------------
scatter_country <- africa_country_summary %>%
  filter(!is.na(avg_digital_adoption), !is.na(avg_ln_climate_finance))

p_scatter_country <- ggplot(
  scatter_country,
  aes(x = avg_digital_adoption, y = avg_ln_climate_finance, size = avg_ln_gdp_pc)
) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "African Country Averages: Digital Adoption and Climate Finance",
    x = "Average digital adoption",
    y = "Average log(1 + climate finance)",
    size = "Avg log GDP per capita"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/scatter_africa_country_avg_digital_vs_climate.png",
  p_scatter_country, width = 9, height = 6, dpi = 300
)

# -----------------------------
# 8. Scatter: financial depth vs climate finance by country average
# -----------------------------
scatter_fin <- africa_country_summary %>%
  filter(!is.na(avg_ln_fin_depth), !is.na(avg_ln_climate_finance))

p_scatter_fin <- ggplot(
  scatter_fin,
  aes(x = avg_ln_fin_depth, y = avg_ln_climate_finance, size = avg_ln_gdp_pc)
) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "African Country Averages: Financial Depth and Climate Finance",
    x = "Average log(1 + financial depth)",
    y = "Average log(1 + climate finance)",
    size = "Avg log GDP per capita"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/scatter_africa_country_avg_fin_depth_vs_climate.png",
  p_scatter_fin, width = 9, height = 6, dpi = 300
)

# -----------------------------
# 9. Faceted country trends: climate finance
# -----------------------------
facet_cf <- africa %>%
  group_by(country, year) %>%
  summarise(
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  semi_join(
    africa_country_summary %>% slice_max(avg_ln_climate_finance, n = 12),
    by = "country"
  )

p_facet_cf <- ggplot(facet_cf, aes(x = year, y = avg_ln_climate_finance)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~ country, scales = "free_y") +
  labs(
    title = "Climate Finance Trends Across Selected African Countries",
    x = "Year",
    y = "Average log(1 + climate finance)"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/facet_africa_climate_finance.png",
  p_facet_cf, width = 12, height = 8, dpi = 300
)

# -----------------------------
# 10. Faceted country trends: digital adoption
# -----------------------------
facet_digital <- africa %>%
  group_by(country, year) %>%
  summarise(
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  semi_join(
    africa_country_summary %>% slice_max(avg_digital_adoption, n = 12),
    by = "country"
  )

p_facet_digital <- ggplot(facet_digital, aes(x = year, y = avg_digital_adoption)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~ country, scales = "free_y") +
  labs(
    title = "Digital Adoption Trends Across Selected African Countries",
    x = "Year",
    y = "Average digital adoption"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/facet_africa_digital_adoption.png",
  p_facet_digital, width = 12, height = 8, dpi = 300
)

# -----------------------------
# 11. Heatmap of climate finance by country-year
# -----------------------------
heat_cf <- africa %>%
  group_by(country, year) %>%
  summarise(
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  semi_join(
    africa_country_summary %>% slice_max(avg_ln_climate_finance, n = 20),
    by = "country"
  )

p_heat_cf <- ggplot(heat_cf, aes(x = year, y = fct_reorder(country, avg_ln_climate_finance, .fun = mean), fill = avg_ln_climate_finance)) +
  geom_tile() +
  labs(
    title = "Heatmap of Climate Finance Across African Countries",
    x = "Year",
    y = "Country",
    fill = "Avg log CF"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/heatmap_africa_climate_finance.png",
  p_heat_cf, width = 11, height = 8, dpi = 300
)

# -----------------------------
# 12. Zero shares by country
# -----------------------------
zero_country <- africa_country_summary %>%
  select(country, pct_zero_climate_finance, pct_zero_green_bonds) %>%
  pivot_longer(
    cols = c(pct_zero_climate_finance, pct_zero_green_bonds),
    names_to = "variable",
    values_to = "percent_zero"
  )

p_zero_country <- ggplot(
  zero_country,
  aes(x = fct_reorder(country, percent_zero), y = percent_zero, fill = variable)
) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "Zero Shares by African Country",
    x = "Country",
    y = "Percent zero",
    fill = "Variable"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/africa_only/plots/zero_shares_by_country.png",
  p_zero_country, width = 11, height = 10, dpi = 300
)

cat("Africa-only tables and plots created successfully.\n")