library(readr)
library(dplyr)
library(plm)
library(lmtest)
library(sandwich)
library(broom)
library(tidyr)

panel_final <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv",
  show_col_types = FALSE
)

# Create lagged regressors within country
panel_lag <- panel_final %>%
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
    ln_co2_lag = lag(ln_co2, 1)
  ) %>%
  ungroup()

# Keep analysis sample
panel_lag_reg <- panel_lag %>%
  filter(sample_group %in% c("Africa", "China", "Canada")) %>%
  select(
    country, year, ln_climate_finance,
    digital_adoption_lag, institutional_quality_lag,
    ln_green_bond_usd_lag, ln_fin_depth_lag,
    ln_gdp_pc_lag, ln_population_lag,
    ln_trade_pct_gdp_lag, ln_co2_lag
  ) %>%
  drop_na(
    ln_climate_finance,
    digital_adoption_lag,
    institutional_quality_lag,
    ln_gdp_pc_lag,
    ln_population_lag
  )

pdata_lag <- pdata.frame(panel_lag_reg, index = c("country", "year"))

m_lag <- plm(
  ln_climate_finance ~ digital_adoption_lag +
    institutional_quality_lag +
    ln_green_bond_usd_lag +
    ln_fin_depth_lag +
    ln_gdp_pc_lag +
    ln_population_lag +
    ln_trade_pct_gdp_lag +
    ln_co2_lag,
  data = pdata_lag,
  model = "within",
  effect = "twoways"
)

m_lag_out <- coeftest(
  m_lag,
  vcov = vcovHC(m_lag, type = "HC1", cluster = "group")
)

print(m_lag_out)

write_csv(
  broom::tidy(m_lag_out),
  "D:/Papers/2026/Dhekra/results/lagged_fe_model.csv"
)

cat("Lagged FE sample rows:", nrow(panel_lag_reg), "\n")
cat("Lagged FE countries:", dplyr::n_distinct(panel_lag_reg$country), "\n")
cat("Lagged FE year range:", min(panel_lag_reg$year), "-", max(panel_lag_reg$year), "\n")