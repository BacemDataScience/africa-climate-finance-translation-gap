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

# Green bond dummy for robustness and interpretation
panel_final <- panel_final %>%
  mutate(
    gb_dummy = if_else(green_bond_usd > 0, 1, 0),
    china_dummy = if_else(sample_group == "China", 1, 0),
    canada_dummy = if_else(sample_group == "Canada", 1, 0)
  )

# Main FE estimation sample
panel_fe <- panel_final %>%
  filter(sample_group %in% c("Africa", "China", "Canada")) %>%
  select(
    country, year, sample_group, ln_climate_finance, digital_adoption,
    institutional_quality, ln_green_bond_usd, gb_dummy,
    ln_fin_depth, ln_gdp_pc, ln_population, ln_trade_pct_gdp, ln_co2,
    china_dummy, canada_dummy
  ) %>%
  drop_na(
    ln_climate_finance, digital_adoption, institutional_quality,
    ln_gdp_pc, ln_population
  )

pdata <- pdata.frame(panel_fe, index = c("country", "year"))

# Model 1: Baseline digital + institutions
m1 <- plm(
  ln_climate_finance ~ digital_adoption + institutional_quality +
    ln_gdp_pc + ln_population,
  data = pdata,
  model = "within",
  effect = "twoways"
)

# Model 2: Add green bonds + financial depth
m2 <- plm(
  ln_climate_finance ~ digital_adoption + institutional_quality +
    ln_green_bond_usd + ln_fin_depth +
    ln_gdp_pc + ln_population + ln_trade_pct_gdp + ln_co2,
  data = pdata,
  model = "within",
  effect = "twoways"
)

# Model 3: Africa baseline with comparison interactions
m3 <- plm(
  ln_climate_finance ~ digital_adoption +
    digital_adoption:china_dummy +
    digital_adoption:canada_dummy +
    institutional_quality + ln_green_bond_usd + ln_fin_depth +
    ln_gdp_pc + ln_population + ln_trade_pct_gdp + ln_co2,
  data = pdata,
  model = "within",
  effect = "twoways"
)

# Robust SE
vcov_m1 <- vcovHC(m1, type = "HC1", cluster = "group")
vcov_m2 <- vcovHC(m2, type = "HC1", cluster = "group")
vcov_m3 <- vcovHC(m3, type = "HC1", cluster = "group")

m1_out <- coeftest(m1, vcov = vcov_m1)
m2_out <- coeftest(m2, vcov = vcov_m2)
m3_out <- coeftest(m3, vcov = vcov_m3)

print(m1_out)
print(m2_out)
print(m3_out)

# Save tidy outputs
tidy_m1 <- broom::tidy(m1_out)
tidy_m2 <- broom::tidy(m2_out)
tidy_m3 <- broom::tidy(m3_out)

write_csv(tidy_m1, "D:/Papers/2026/Dhekra/results/fe_model_1.csv")
write_csv(tidy_m2, "D:/Papers/2026/Dhekra/results/fe_model_2.csv")
write_csv(tidy_m3, "D:/Papers/2026/Dhekra/results/fe_model_3.csv")

# Hausman test: FE vs RE on Model 2 specification
m2_re <- plm(
  ln_climate_finance ~ digital_adoption + institutional_quality +
    ln_green_bond_usd + ln_fin_depth +
    ln_gdp_pc + ln_population + ln_trade_pct_gdp + ln_co2,
  data = pdata,
  model = "random"
)

hausman_m2 <- phtest(m2, m2_re)
print(hausman_m2)

capture.output(
  hausman_m2,
  file = "D:/Papers/2026/Dhekra/results/hausman_model_2.txt"
)