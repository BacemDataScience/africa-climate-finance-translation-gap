library(readr)
library(dplyr)
library(tidyr)
library(janitor)

fin_raw <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/wb_fin_depth.csv",
  skip = 4,
  show_col_types = FALSE
) %>%
  clean_names()

year_cols <- names(fin_raw)[grepl("^x\\d{4}$", names(fin_raw))]

fin_clean <- fin_raw %>%
  select(country_name, country_code, all_of(year_cols)) %>%
  pivot_longer(
    cols = all_of(year_cols),
    names_to = "year",
    values_to = "fin_depth"
  ) %>%
  mutate(
    year = as.integer(sub("^x", "", year))
  ) %>%
  rename(
    country = country_name,
    iso3 = country_code
  ) %>%
  filter(!is.na(fin_depth))

write_csv(
  fin_clean,
  "D:/Papers/2026/Dhekra/data_processed/fin_depth_clean.csv"
)