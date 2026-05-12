library(readxl)
library(dplyr)
library(janitor)

wgi_raw <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/wgi_data.xlsx"
) %>%
  clean_names()

names(wgi_raw)
glimpse(wgi_raw)
head(wgi_raw, 10)