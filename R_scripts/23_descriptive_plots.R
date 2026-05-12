library(readr)
library(dplyr)
library(ggplot2)

panel_final <- read_csv(
  "D:/Papers/2026/Dhekra/data_processed/panel_final.csv",
  show_col_types = FALSE
)

plot_data <- panel_final %>%
  filter(sample_group %in% c("Africa", "China", "Canada")) %>%
  group_by(sample_group, year) %>%
  summarise(
    avg_ln_climate_finance = mean(ln_climate_finance, na.rm = TRUE),
    avg_digital_adoption = mean(digital_adoption, na.rm = TRUE),
    avg_institutional_quality = mean(institutional_quality, na.rm = TRUE),
    avg_ln_green_bond_usd = mean(ln_green_bond_usd, na.rm = TRUE),
    .groups = "drop"
  )

# Plot 1: climate finance trends
p1 <- ggplot(plot_data, aes(x = year, y = avg_ln_climate_finance, linetype = sample_group)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Average Climate Finance Over Time",
    x = "Year",
    y = "Average log(1 + climate finance)",
    linetype = "Group"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plot_climate_finance_trends.png",
  p1, width = 8, height = 5, dpi = 300
)

# Plot 2: digital adoption trends
p2 <- ggplot(plot_data, aes(x = year, y = avg_digital_adoption, linetype = sample_group)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Average Digital Adoption Over Time",
    x = "Year",
    y = "Average digital adoption",
    linetype = "Group"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plot_digital_adoption_trends.png",
  p2, width = 8, height = 5, dpi = 300
)

# Plot 3: institutional quality trends
p3 <- ggplot(plot_data, aes(x = year, y = avg_institutional_quality, linetype = sample_group)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Average Institutional Quality Over Time",
    x = "Year",
    y = "Average institutional quality",
    linetype = "Group"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plot_institutional_quality_trends.png",
  p3, width = 8, height = 5, dpi = 300
)

# Plot 4: green bond trends
p4 <- ggplot(plot_data, aes(x = year, y = avg_ln_green_bond_usd, linetype = sample_group)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Average Green Bond Issuance Over Time",
    x = "Year",
    y = "Average log(1 + green bond issuance)",
    linetype = "Group"
  ) +
  theme_minimal()

ggsave(
  "D:/Papers/2026/Dhekra/results/plot_green_bond_trends.png",
  p4, width = 8, height = 5, dpi = 300
)

write_csv(
  plot_data,
  "D:/Papers/2026/Dhekra/results/descriptive_plot_data.csv"
)

print(plot_data)