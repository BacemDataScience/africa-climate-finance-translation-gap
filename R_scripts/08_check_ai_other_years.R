library(readxl)
library(dplyr)
library(janitor)

ai_2023_raw <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/ai_2023.xlsx"
) %>% clean_names()

ai_2024_raw <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/ai_2024.xlsx"
) %>% clean_names()

ai_2025_raw <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/ai_2025.xlsx"
) %>% clean_names()

names(ai_2023_raw)
names(ai_2024_raw)
names(ai_2025_raw)