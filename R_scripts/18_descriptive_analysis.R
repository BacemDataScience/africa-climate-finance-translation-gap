library(readr)
library(dplyr)
library(psych)

panel_final <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv",
  show_col_types = FALSE
)

# Main variables for descriptive stats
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

# Descriptive statistics
desc_stats <- psych::describe(desc_data)

write_csv(
  as.data.frame(desc_stats),
  "D:/Papers/2026/Dhekra/results/descriptive_statistics.csv"
)

# By sample group
desc_by_group <- panel_final %>%
  group_by(sample_group) %>%
  summarise(
    n = n(),
    mean_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    mean_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    mean_ai_readiness = mean(ai_readiness_index, na.rm = TRUE),
    mean_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    mean_ln_green_bond_usd = mean(ln_green_bond_usd, na.rm = TRUE),
    mean_ln_fin_depth = mean(ln_fin_depth, na.rm = TRUE),
    mean_ln_gdp_pc = mean(ln_gdp_pc, na.rm = TRUE),
    mean_ln_population = mean(ln_population, na.rm = TRUE),
    mean_ln_trade_pct_gdp = mean(ln_trade_pct_gdp, na.rm = TRUE),
    mean_ln_co2 = mean(ln_co2, na.rm = TRUE)
  )

write_csv(
  desc_by_group,
  "D:/Papers/2026/Dhekra/results/descriptive_by_group.csv"
)

# Correlation matrix for core variables
corr_data <- panel_final %>%
  select(
    ln_climate_finance,
    digital_adoption,
    institutional_quality,
    ln_green_bond_usd,
    ln_fin_depth,
    ln_gdp_pc,
    ln_population,
    ln_trade_pct_gdp,
    ln_co2
  )

corr_matrix <- cor(corr_data, use = "pairwise.complete.obs")

write.csv(
  corr_matrix,
  "D:/Papers/2026/Dhekra/results/correlation_matrix.csv",
  row.names = TRUE
)

print(desc_stats)
print(desc_by_group)
print(corr_matrix)