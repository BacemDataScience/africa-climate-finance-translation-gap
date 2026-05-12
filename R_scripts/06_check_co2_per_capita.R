library(readr)
library(dplyr)
library(janitor)

co2_raw <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/co2_per_capita.csv",
  show_col_types = FALSE
) %>%
  clean_names()

names(co2_raw)
glimpse(co2_raw)
head(co2_raw, 10)