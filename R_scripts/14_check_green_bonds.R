library(readr)
library(dplyr)
library(janitor)

gb_raw <- read_csv(
  "D:/Papers/2026/Dhekra/data_raw/climatebonds_raw.csv",
  show_col_types = FALSE
) %>%
  clean_names()

names(gb_raw)
glimpse(gb_raw)
head(gb_raw, 10)