library(readxl)
library(dplyr)
library(janitor)
library(readr)

ai_2022 <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/ai_2022.xlsx"
) %>%
  clean_names() %>%
  transmute(
    country = country,
    ai_readiness = total,
    year = 2022
  )

ai_2023 <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/ai_2023.xlsx"
) %>%
  clean_names() %>%
  transmute(
    country = country,
    ai_readiness = total,
    year = 2023
  )

ai_2024 <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/ai_2024.xlsx"
) %>%
  clean_names() %>%
  transmute(
    country = country,
    ai_readiness = x2024_total,
    year = 2024
  )

ai_2025 <- read_excel(
  "D:/Papers/2026/Dhekra/data_raw/ai_2025.xlsx"
) %>%
  clean_names() %>%
  transmute(
    country = country,
    ai_readiness = total_score,
    year = 2025
  )

ai_clean <- bind_rows(ai_2022, ai_2023, ai_2024, ai_2025) %>%
  filter(!is.na(ai_readiness))

write_csv(
  ai_clean,
  "D:/Papers/2026/Dhekra/data_processed/ai_readiness_clean.csv"
)