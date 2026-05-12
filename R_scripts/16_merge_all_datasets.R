library(readr)
library(dplyr)

internet <- read_csv("D:/Papers/2026/Dhekra/data_processed/internet_users_h.csv", show_col_types = FALSE)
fin     <- read_csv("D:/Papers/2026/Dhekra/data_processed/fin_depth_h.csv", show_col_types = FALSE)
gdp     <- read_csv("D:/Papers/2026/Dhekra/data_processed/gdp_pc_h.csv", show_col_types = FALSE)
pop     <- read_csv("D:/Papers/2026/Dhekra/data_processed/population_h.csv", show_col_types = FALSE)
trade   <- read_csv("D:/Papers/2026/Dhekra/data_processed/trade_pct_gdp_h.csv", show_col_types = FALSE)
co2     <- read_csv("D:/Papers/2026/Dhekra/data_processed/co2_h.csv", show_col_types = FALSE)
ai      <- read_csv("D:/Papers/2026/Dhekra/data_processed/ai_readiness_h.csv", show_col_types = FALSE)
wgi     <- read_csv("D:/Papers/2026/Dhekra/data_processed/wgi_h.csv", show_col_types = FALSE)
oecd    <- read_csv("D:/Papers/2026/Dhekra/data_processed/oecd_climate_finance_h.csv", show_col_types = FALSE)
gb      <- read_csv("D:/Papers/2026/Dhekra/data_processed/green_bonds_h.csv", show_col_types = FALSE)

# base panel from internet because it has broad coverage
panel_merged <- internet %>%
  full_join(fin,   by = c("country", "iso3", "year")) %>%
  full_join(gdp,   by = c("country", "iso3", "year")) %>%
  full_join(pop,   by = c("country", "iso3", "year")) %>%
  full_join(trade, by = c("country", "iso3", "year")) %>%
  full_join(co2,   by = c("country", "iso3", "year")) %>%
  full_join(wgi,   by = c("country", "iso3", "year")) %>%
  full_join(oecd,  by = c("country", "iso3", "year")) %>%
  full_join(ai,    by = c("country", "year")) %>%
  full_join(gb,    by = c("country", "year"))

write_csv(
  panel_merged,
  "D:/Papers/2026/Dhekra/data_processed/panel_merged_raw.csv"
)

glimpse(panel_merged)
summary(panel_merged)