library(readr)
library(dplyr)
library(janitor)
library(lubridate)

gb_clean <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/climatebonds_raw.csv",
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(
    year = year(issue_date)
  ) %>%
  select(
    country = issuer_country,
    year,
    green_bond_usd = size_usd_equivalent
  ) %>%
  filter(!is.na(country), !is.na(year)) %>%
  group_by(country, year) %>%
  summarise(
    green_bond_usd = sum(green_bond_usd, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  gb_clean,
  "D:/Papers/2026/Dhekra/data_processed/green_bonds_clean.csv"
)

print(names(gb_clean))
print(head(gb_clean, 10))
