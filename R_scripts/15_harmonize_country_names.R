library(readr)
library(dplyr)
library(stringr)

# ---------- helper function ----------
clean_country_names <- function(df, country_col = "country") {
  df %>%
    mutate(
      !!country_col := str_trim(.data[[country_col]]),
      !!country_col := str_replace_all(.data[[country_col]], "\\s+", " "),
      !!country_col := recode(.data[[country_col]],
                              
                              # common harmonizations across WB / OECD / AI / Climate Bonds
                              "United States of America" = "United States",
                              "United States of America (the)" = "United States",
                              "Russian Federation" = "Russia",
                              "Korea, Rep." = "South Korea",
                              "Republic of Korea" = "South Korea",
                              "Korea (the Republic of)" = "South Korea",
                              "Korea, Dem. People's Rep." = "North Korea",
                              "Egypt, Arab Rep." = "Egypt",
                              "Iran, Islamic Rep." = "Iran",
                              "Iran (Islamic Republic of)" = "Iran",
                              "Venezuela, RB" = "Venezuela",
                              "Venezuela (Bolivarian Republic of)" = "Venezuela",
                              "Yemen, Rep." = "Yemen",
                              "Syrian Arab Republic" = "Syria",
                              "Lao PDR" = "Laos",
                              "Lao People's Democratic Republic" = "Laos",
                              "Slovak Republic" = "Slovakia",
                              "Kyrgyz Republic" = "Kyrgyzstan",
                              "Czechia" = "Czech Republic",
                              "Türkiye" = "Turkey",
                              "Turkiye" = "Turkey",
                              "Bahamas, The" = "Bahamas",
                              "Gambia, The" = "Gambia",
                              "Congo, Dem. Rep." = "Democratic Republic of the Congo",
                              "Congo, Rep." = "Republic of the Congo",
                              "Congo (Kinshasa)" = "Democratic Republic of the Congo",
                              "Congo (Brazzaville)" = "Republic of the Congo",
                              "West Bank and Gaza" = "Palestine",
                              "Hong Kong SAR, China" = "Hong Kong",
                              "Macao SAR, China" = "Macao",
                              "Brunei Darussalam" = "Brunei",
                              "Cabo Verde" = "Cape Verde",
                              "Eswatini" = "Swaziland",
                              "North Macedonia" = "Macedonia",
                              "Micronesia, Fed. Sts." = "Micronesia",
                              "St. Kitts and Nevis" = "Saint Kitts and Nevis",
                              "St. Lucia" = "Saint Lucia",
                              "St. Vincent and the Grenadines" = "Saint Vincent and the Grenadines",
                              "Antigua and Barbuda" = "Antigua and Barbuda",
                              "United Arab Emirates" = "United Arab Emirates"
      )
    )
}

# ---------- load cleaned files ----------
internet <- read_csv("D:/Papers/2026/Dhekra/data_processed/internet_users_clean.csv", show_col_types = FALSE)
fin     <- read_csv("D:/Papers/2026/Dhekra/data_processed/fin_depth_clean.csv", show_col_types = FALSE)
gdp     <- read_csv("D:/Papers/2026/Dhekra/data_processed/gdp_pc_clean.csv", show_col_types = FALSE)
pop     <- read_csv("D:/Papers/2026/Dhekra/data_processed/population_clean.csv", show_col_types = FALSE)
trade   <- read_csv("D:/Papers/2026/Dhekra/data_processed/trade_pct_gdp_clean.csv", show_col_types = FALSE)
co2     <- read_csv("D:/Papers/2026/Dhekra/data_processed/co2_clean.csv", show_col_types = FALSE)
ai      <- read_csv("D:/Papers/2026/Dhekra/data_processed/ai_readiness_clean.csv", show_col_types = FALSE)
wgi     <- read_csv("D:/Papers/2026/Dhekra/data_processed/wgi_clean.csv", show_col_types = FALSE)
oecd    <- read_csv("D:/Papers/2026/Dhekra/data_processed/oecd_climate_finance_clean.csv", show_col_types = FALSE)
gb      <- read_csv("D:/Papers/2026/Dhekra/data_processed/green_bonds_clean.csv", show_col_types = FALSE)

# ---------- harmonize ----------
internet_h <- clean_country_names(internet)
fin_h      <- clean_country_names(fin)
gdp_h      <- clean_country_names(gdp)
pop_h      <- clean_country_names(pop)
trade_h    <- clean_country_names(trade)
co2_h      <- clean_country_names(co2)
ai_h       <- clean_country_names(ai)
wgi_h      <- clean_country_names(wgi)
oecd_h     <- clean_country_names(oecd)
gb_h       <- clean_country_names(gb)

# ---------- save harmonized versions ----------
write_csv(internet_h, "D:/Papers/2026/Dhekra/data_processed/internet_users_h.csv")
write_csv(fin_h,      "D:/Papers/2026/Dhekra/data_processed/fin_depth_h.csv")
write_csv(gdp_h,      "D:/Papers/2026/Dhekra/data_processed/gdp_pc_h.csv")
write_csv(pop_h,      "D:/Papers/2026/Dhekra/data_processed/population_h.csv")
write_csv(trade_h,    "D:/Papers/2026/Dhekra/data_processed/trade_pct_gdp_h.csv")
write_csv(co2_h,      "D:/Papers/2026/Dhekra/data_processed/co2_h.csv")
write_csv(ai_h,       "D:/Papers/2026/Dhekra/data_processed/ai_readiness_h.csv")
write_csv(wgi_h,      "D:/Papers/2026/Dhekra/data_processed/wgi_h.csv")
write_csv(oecd_h,     "D:/Papers/2026/Dhekra/data_processed/oecd_climate_finance_h.csv")
write_csv(gb_h,       "D:/Papers/2026/Dhekra/data_processed/green_bonds_h.csv")

cat("Country harmonization done.\n")