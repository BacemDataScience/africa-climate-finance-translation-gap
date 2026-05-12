library(readr)
library(dplyr)
library(tidyr)
library(janitor)

trade_raw <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/wb_trade_pct_gdp.csv",
  skip = 4,
  show_col_types = FALSE
) %>%
  clean_names()

year_cols <- names(trade_raw)[grepl("^x\\d{4}$", names(trade_raw))]

trade_clean <- trade_raw %>%
  select(country_name, country_code, all_of(year_cols)) %>%
  pivot_longer(
    cols = all_of(year_cols),
    names_to = "year",
    values_to = "trade_pct_gdp"
  ) %>%
  mutate(
    year = as.integer(sub("^x", "", year))
  ) %>%
  rename(
    country = country_name,
    iso3 = country_code
  ) %>%
  filter(!is.na(trade_pct_gdp))

write_csv(
  trade_clean,
  "D:/Papers/2026/Dhekra/data_processed/trade_pct_gdp_clean.csv"
)