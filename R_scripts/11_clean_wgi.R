library(readxl)
library(dplyr)
library(janitor)
library(readr)

# Read the three sheets we need
ge_raw <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/wgi_data.xlsx",
  sheet = "ge"
) %>%
  clean_names()

rq_raw <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/wgi_data.xlsx",
  sheet = "rq"
) %>%
  clean_names()

rl_raw <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/wgi_data.xlsx",
  sheet = "rl"
) %>%
  clean_names()

# Keep only needed columns and rename score variable
ge_clean <- ge_raw %>%
  transmute(
    country = economy_name,
    iso3 = economy_code,
    year = year,
    ge = governance_score_0_100
  )

rq_clean <- rq_raw %>%
  transmute(
    country = economy_name,
    iso3 = economy_code,
    year = year,
    rq = governance_score_0_100
  )

rl_clean <- rl_raw %>%
  transmute(
    country = economy_name,
    iso3 = economy_code,
    year = year,
    rl = governance_score_0_100
  )

# Merge the three governance dimensions
wgi_clean <- ge_clean %>%
  left_join(rq_clean, by = c("country", "iso3", "year")) %>%
  left_join(rl_clean, by = c("country", "iso3", "year")) %>%
  mutate(
    inst_quality = (ge + rq + rl) / 3
  ) %>%
  filter(!is.na(inst_quality))

# Save cleaned file
write_csv(
  wgi_clean,
  "D:/Papers/2026/Dhekra/data_processed/wgi_clean.csv"
)

# Quick check
print(names(wgi_clean))
print(head(wgi_clean, 10))