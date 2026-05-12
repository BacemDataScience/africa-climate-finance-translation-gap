library(readxl)
library(dplyr)
library(janitor)

ai_2022_raw <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/ai_2022.xlsx"
) %>%
  clean_names()

names(ai_2022_raw)
glimpse(ai_2022_raw)
head(ai_2022_raw, 10)