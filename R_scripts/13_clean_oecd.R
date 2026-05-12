library(readr)
library(dplyr)
library(janitor)

oecd_clean <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/oecd_climate_finance.csv",
  show_col_types = FALSE
) %>%
  clean_names() %>%
  
  select(
    country = recipient_2,
    iso3 = recipient,
    year = time_period,
    climate_finance = obs_value
  ) %>%
  
  filter(!is.na(climate_finance)) %>%
  
  # 🔥 IMPORTANT: aggregate per country-year
  group_by(country, iso3, year) %>%
  summarise(
    climate_finance = sum(climate_finance, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  oecd_clean,
  "D:/Papers/2026/Dhekra/data_processed/oecd_climate_finance_clean.csv"
)