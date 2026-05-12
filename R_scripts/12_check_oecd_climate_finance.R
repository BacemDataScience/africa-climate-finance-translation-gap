library(readr)
library(dplyr)
library(janitor)

oecd_raw <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/oecd_climate_finance.csv",
  show_col_types = FALSE
) %>%
  clean_names()

names(oecd_raw)
glimpse(oecd_raw)
head(oecd_raw, 10)