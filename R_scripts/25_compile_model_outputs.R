library(readr)
library(dplyr)

m2  <- read_csv("D:/Papers/2026/Dhekra/results/fe_model_2.csv", show_col_types = FALSE) %>%
  mutate(model = "FE main")
m3  <- read_csv("D:/Papers/2026/Dhekra/results/fe_model_3.csv", show_col_types = FALSE) %>%
  mutate(model = "FE comparative")
r1  <- read_csv("D:/Papers/2026/Dhekra/results/robustness_gb_dummy.csv", show_col_types = FALSE) %>%
  mutate(model = "Robustness GB dummy")
r3  <- read_csv("D:/Papers/2026/Dhekra/results/robustness_africa_only.csv", show_col_types = FALSE) %>%
  mutate(model = "Robustness Africa only")
lag <- read_csv("D:/Papers/2026/Dhekra/results/lagged_fe_model.csv", show_col_types = FALSE) %>%
  mutate(model = "Lagged FE")
ai1 <- read_csv("D:/Papers/2026/Dhekra/results/ai_model_1.csv", show_col_types = FALSE) %>%
  mutate(model = "AI restricted")

all_models <- bind_rows(m2, m3, r1, r3, lag, ai1)

write_csv(
  all_models,
  "D:/Papers/2026/Dhekra/results/all_model_outputs_compiled.csv"
)

print(all_models)