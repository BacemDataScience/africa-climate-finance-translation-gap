library(readr)
library(dplyr)
library(janitor)

co2_clean <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/co2_per_capita.csv",
  show_col_types = FALSE
) %>%
  clean_names() %>%   # 🔥 THIS WAS MISSING
  rename(
    country = entity,
    iso3 = code,
    co2 = co2_emissions_per_capita
  ) %>%
  filter(!is.na(co2))

write_csv(
  co2_clean,
  "D:/Papers/2026/Dhekra/data_processed/co2_clean.csv"
)