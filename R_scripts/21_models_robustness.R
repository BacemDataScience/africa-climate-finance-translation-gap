library(readr)
library(dplyr)
library(plm)
library(lmtest)
library(sandwich)
library(broom)

panel_final <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv",
  show_col_types = FALSE
) %>%
  mutate(
    gb_dummy = if_else(green_bond_usd > 0, 1, 0),
    post_2015 = if_else(year >= 2015, 1, 0)
  )

# -------- Robustness 1: green bond dummy instead of logged amount --------
rob1_data <- panel_final %>%
  filter(sample_group %in% c("Africa", "China", "Canada")) %>%
  select(
    country, year, ln_climate_finance, digital_adoption,
    institutional_quality, gb_dummy, ln_fin_depth,
    ln_gdp_pc, ln_population, ln_trade_pct_gdp, ln_co2
  ) %>%
  drop_na(
    ln_climate_finance, digital_adoption, institutional_quality,
    ln_gdp_pc, ln_population
  )

pdata_rob1 <- pdata.frame(rob1_data, index = c("country", "year"))

rob1 <- plm(
  ln_climate_finance ~ digital_adoption + institutional_quality +
    gb_dummy + ln_fin_depth + ln_gdp_pc + ln_population +
    ln_trade_pct_gdp + ln_co2,
  data = pdata_rob1,
  model = "within",
  effect = "twoways"
)

rob1_out <- coeftest(rob1, vcov = vcovHC(rob1, type = "HC1", cluster = "group"))
print(rob1_out)
write_csv(broom::tidy(rob1_out), "D:/Papers/2026/Dhekra/results/robustness_gb_dummy.csv")

# -------- Robustness 2: post-2015 sample --------
rob2_data <- panel_final %>%
  filter(sample_group %in% c("Africa", "China", "Canada"), year >= 2015) %>%
  select(
    country, year, ln_climate_finance, digital_adoption,
    institutional_quality, ln_green_bond_usd, ln_fin_depth,
    ln_gdp_pc, ln_population, ln_trade_pct_gdp, ln_co2
  ) %>%
  drop_na(
    ln_climate_finance, digital_adoption, institutional_quality,
    ln_gdp_pc, ln_population
  )

pdata_rob2 <- pdata.frame(rob2_data, index = c("country", "year"))

rob2 <- plm(
  ln_climate_finance ~ digital_adoption + institutional_quality +
    ln_green_bond_usd + ln_fin_depth + ln_gdp_pc + ln_population +
    ln_trade_pct_gdp + ln_co2,
  data = pdata_rob2,
  model = "within",
  effect = "twoways"
)

rob2_out <- coeftest(rob2, vcov = vcovHC(rob2, type = "HC1", cluster = "group"))
print(rob2_out)
write_csv(broom::tidy(rob2_out), "D:/Papers/2026/Dhekra/results/robustness_post2015.csv")

# -------- Robustness 3: Africa-only FE --------
rob3_data <- panel_final %>%
  filter(sample_group == "Africa") %>%
  select(
    country, year, ln_climate_finance, digital_adoption,
    institutional_quality, ln_green_bond_usd, ln_fin_depth,
    ln_gdp_pc, ln_population, ln_trade_pct_gdp, ln_co2
  ) %>%
  drop_na(
    ln_climate_finance, digital_adoption, institutional_quality,
    ln_gdp_pc, ln_population
  )

pdata_rob3 <- pdata.frame(rob3_data, index = c("country", "year"))

rob3 <- plm(
  ln_climate_finance ~ digital_adoption + institutional_quality +
    ln_green_bond_usd + ln_fin_depth + ln_gdp_pc + ln_population +
    ln_trade_pct_gdp + ln_co2,
  data = pdata_rob3,
  model = "within",
  effect = "twoways"
)

rob3_out <- coeftest(rob3, vcov = vcovHC(rob3, type = "HC1", cluster = "group"))
print(rob3_out)
write_csv(broom::tidy(rob3_out), "D:/Papers/2026/Dhekra/results/robustness_africa_only.csv")