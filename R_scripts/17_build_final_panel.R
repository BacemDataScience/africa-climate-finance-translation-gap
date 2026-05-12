library(readr)
library(dplyr)

panel <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_merged_raw.csv",
  show_col_types = FALSE
)

# restrict to study years
panel_final <- panel %>%
  filter(year >= 2000, year <= 2025) %>%
  
  # region coding for your study
  mutate(
    region_group = case_when(
      country == "China" ~ "China",
      country == "Canada" ~ "Canada",
      TRUE ~ "Other"
    ),
    africa = if_else(
      country %in% c(
        "Algeria","Angola","Benin","Botswana","Burkina Faso","Burundi","Cabo Verde",
        "Cameroon","Central African Republic","Chad","Comoros","Democratic Republic of the Congo",
        "Republic of the Congo","Cote d'Ivoire","Djibouti","Egypt","Equatorial Guinea","Eritrea",
        "Eswatini","Ethiopia","Gabon","Gambia","Ghana","Guinea","Guinea-Bissau","Kenya","Lesotho",
        "Liberia","Libya","Madagascar","Malawi","Mali","Mauritania","Mauritius","Morocco",
        "Mozambique","Namibia","Niger","Nigeria","Rwanda","Sao Tome and Principe","Senegal",
        "Seychelles","Sierra Leone","Somalia","South Africa","South Sudan","Sudan","Tanzania",
        "Togo","Tunisia","Uganda","Zambia","Zimbabwe"
      ),
      1, 0
    ),
    sample_group = case_when(
      country == "China" ~ "China",
      country == "Canada" ~ "Canada",
      africa == 1 ~ "Africa",
      TRUE ~ "Other"
    )
  ) %>%
  
  # keep only study sample
  filter(sample_group %in% c("China", "Canada", "Africa")) %>%
  
  # replace missing climate finance and green bond issuance with zero if appropriate
  mutate(
    climate_finance = if_else(is.na(climate_finance), 0, climate_finance),
    green_bond_usd  = if_else(is.na(green_bond_usd), 0, green_bond_usd)
  ) %>%
  
  # logs
  mutate(
    ln_climate_finance = log1p(climate_finance),
    ln_green_bond_usd  = log1p(green_bond_usd),
    ln_gdp_pc          = log(gdp_pc),
    ln_population      = log(population),
    ln_fin_depth       = log1p(fin_depth),
    ln_trade_pct_gdp   = log1p(trade_pct_gdp),
    ln_co2             = log1p(co2)
  ) %>%
  
  # rename key variables to match paper language
  rename(
    digital_adoption = internet_users_pct,
    ai_readiness_index = ai_readiness,
    institutional_quality = inst_quality
  ) %>%
  
  arrange(country, year)

write_csv(
  panel_final,
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv"
)

# quick diagnostics
cat("Rows:", nrow(panel_final), "\n")
cat("Countries:", n_distinct(panel_final$country), "\n")
cat("Years:", min(panel_final$year, na.rm = TRUE), "-", max(panel_final$year, na.rm = TRUE), "\n")

print(names(panel_final))
print(head(panel_final, 10))