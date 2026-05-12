library(readr)
library(dplyr)
library(tidyr)
library(janitor)

pop_raw <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/wb_population.csv",
  skip = 4,
  show_col_types = FALSE
) %>%
  clean_names()

year_cols <- names(pop_raw)[grepl("^x\\d{4}$", names(pop_raw))]

pop_clean <- pop_raw %>%
  select(country_name, country_code, all_of(year_cols)) %>%
  pivot_longer(
    cols = all_of(year_cols),
    names_to = "year",
    values_to = "population"
  ) %>%
  mutate(
    year = as.integer(sub("^x", "", year))
  ) %>%
  rename(
    country = country_name,
    iso3 = country_code
  ) %>%
  filter(!is.na(population))

write_csv(
  pop_clean,
  "D:/Papers/2026/Dhekra/data_processed/population_clean.csv"
)