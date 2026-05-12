library(readr)
library(dplyr)

panel_final <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv",
  show_col_types = FALSE
)

# Missing values by variable
missing_summary <- tibble(
  variable = names(panel_final),
  n_missing = sapply(panel_final, function(x) sum(is.na(x))),
  pct_missing = sapply(panel_final, function(x) mean(is.na(x)) * 100)
)

write_csv(
  missing_summary,
  "D:/Papers/2026/Dhekra/results/missingness_summary.csv"
)

# Coverage by sample group
coverage_summary <- panel_final %>%
  group_by(sample_group) %>%
  summarise(
    n_obs = n(),
    n_countries = n_distinct(country),
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    pct_ai_nonmissing = mean(!is.na(ai_readiness_index)) * 100,
    pct_digital_nonmissing = mean(!is.na(digital_adoption)) * 100,
    pct_inst_nonmissing = mean(!is.na(institutional_quality)) * 100,
    pct_fin_depth_nonmissing = mean(!is.na(fin_depth)) * 100,
    pct_trade_nonmissing = mean(!is.na(trade_pct_gdp)) * 100
  )

write_csv(
  coverage_summary,
  "D:/Papers/2026/Dhekra/results/coverage_summary.csv"
)

# Country-year counts
country_years <- panel_final %>%
  group_by(country) %>%
  summarise(
    n_years = n(),
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE)
  ) %>%
  arrange(desc(n_years), country)

write_csv(
  country_years,
  "D:/Papers/2026/Dhekra/results/country_year_counts.csv"
)

print(missing_summary)
print(coverage_summary)
print(country_years)