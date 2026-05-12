library(readr)
library(dplyr)
library(tidyr)
library(janitor)

internet_raw <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/wb_internet_users.csv",
  skip = 4,
  show_col_types = FALSE
) %>%
  clean_names()

# Keep columns like x1990, x1991, ... x2025
year_cols <- names(internet_raw)[grepl("^x\\d{4}$", names(internet_raw))]

internet_clean <- internet_raw %>%
  select(country_name, country_code, all_of(year_cols)) %>%
  pivot_longer(
    cols = all_of(year_cols),
    names_to = "year",
    values_to = "internet_users_pct"
  ) %>%
  mutate(
    year = as.integer(sub("^x", "", year))
  ) %>%
  rename(
    country = country_name,
    iso3 = country_code
  ) %>%
  filter(!is.na(internet_users_pct))

write_csv(
  internet_clean,
  "D:/Papers/2026/Dhekra/data_processed/internet_users_clean.csv"
)