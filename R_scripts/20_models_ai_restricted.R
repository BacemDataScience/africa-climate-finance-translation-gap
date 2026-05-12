library(readr)
library(dplyr)
library(plm)
library(lmtest)
library(sandwich)
library(broom)

panel_final <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv",
  show_col_types = FALSE
)

panel_final <- panel_final %>%
  mutate(
    china_dummy = if_else(sample_group == "China", 1, 0),
    canada_dummy = if_else(sample_group == "Canada", 1, 0)
  )

# Restricted sample where AI exists
panel_ai <- panel_final %>%
  filter(sample_group %in% c("Africa", "China", "Canada")) %>%
  filter(!is.na(ai_readiness_index)) %>%
  select(
    country, year, sample_group, ln_climate_finance, digital_adoption,
    ai_readiness_index, institutional_quality, ln_green_bond_usd,
    ln_fin_depth, ln_gdp_pc, ln_population, ln_trade_pct_gdp, ln_co2,
    china_dummy, canada_dummy
  ) %>%
  drop_na(
    ln_climate_finance, digital_adoption, ai_readiness_index,
    institutional_quality, ln_gdp_pc, ln_population
  )

pdata_ai <- pdata.frame(panel_ai, index = c("country", "year"))

# AI model 1
ai_m1 <- plm(
  ln_climate_finance ~ digital_adoption + ai_readiness_index +
    institutional_quality + ln_green_bond_usd + ln_fin_depth +
    ln_gdp_pc + ln_population + ln_trade_pct_gdp + ln_co2,
  data = pdata_ai,
  model = "within",
  effect = "twoways"
)

# AI model 2 with comparative interactions
ai_m2 <- plm(
  ln_climate_finance ~ digital_adoption + ai_readiness_index +
    ai_readiness_index:china_dummy +
    ai_readiness_index:canada_dummy +
    institutional_quality + ln_green_bond_usd + ln_fin_depth +
    ln_gdp_pc + ln_population + ln_trade_pct_gdp + ln_co2,
  data = pdata_ai,
  model = "within",
  effect = "twoways"
)

vcov_ai_m1 <- vcovHC(ai_m1, type = "HC1", cluster = "group")
vcov_ai_m2 <- vcovHC(ai_m2, type = "HC1", cluster = "group")

ai_m1_out <- coeftest(ai_m1, vcov = vcov_ai_m1)
ai_m2_out <- coeftest(ai_m2, vcov = vcov_ai_m2)

print(ai_m1_out)
print(ai_m2_out)

write_csv(broom::tidy(ai_m1_out), "D:/Papers/2026/Dhekra/results/ai_model_1.csv")
write_csv(broom::tidy(ai_m2_out), "D:/Papers/2026/Dhekra/results/ai_model_2.csv")

cat("AI sample rows:", nrow(panel_ai), "\n")
cat("AI sample countries:", dplyr::n_distinct(panel_ai$country), "\n")
cat("AI sample year range:", min(panel_ai$year), "-", max(panel_ai$year), "\n")