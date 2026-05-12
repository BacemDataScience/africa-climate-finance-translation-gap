# ============================================================
# 32_prepare_reproducibility_package.R
# Purpose:
# 1. Check all R scripts
# 2. Detect packages used
# 3. Detect possible file path issues
# 4. Create one combined master script
# 5. Prepare online reproducibility package
# ============================================================

library(fs)
library(readr)
library(dplyr)
library(stringr)
library(purrr)
library(tibble)

# -----------------------------
# 1. Paths
# -----------------------------
base_dir <- "D:/Papers/2026/Dhekra"

scripts_dir <- file.path(base_dir, "scripts")
processed_dir <- file.path(base_dir, "data_processed")
results_dir <- file.path(base_dir, "results")

repro_dir <- file.path(base_dir, "reproducibility_package")
repro_scripts_dir <- file.path(repro_dir, "R_scripts")
repro_data_dir <- file.path(repro_dir, "data_processed")
repro_results_dir <- file.path(repro_dir, "selected_results")
repro_docs_dir <- file.path(repro_dir, "documentation")

dir_create(repro_dir)
dir_create(repro_scripts_dir)
dir_create(repro_data_dir)
dir_create(repro_results_dir)
dir_create(repro_docs_dir)

# -----------------------------
# 2. Locate scripts
# -----------------------------
r_scripts <- dir_ls(scripts_dir, regexp = "\\.R$", recurse = FALSE)

script_index <- tibble(
  script_number = seq_along(r_scripts),
  script_name = path_file(r_scripts),
  script_path = as.character(r_scripts)
)

write_csv(script_index, file.path(repro_docs_dir, "script_index.csv"))

# -----------------------------
# 3. Basic script syntax check
# -----------------------------
syntax_check <- map_dfr(r_scripts, function(f) {
  result <- tryCatch(
    {
      parse(f)
      tibble(
        script = path_file(f),
        syntax_ok = TRUE,
        error_message = NA_character_
      )
    },
    error = function(e) {
      tibble(
        script = path_file(f),
        syntax_ok = FALSE,
        error_message = e$message
      )
    }
  )
  result
})

write_csv(syntax_check, file.path(repro_docs_dir, "script_syntax_check.csv"))

# -----------------------------
# 4. Extract packages used
# -----------------------------
extract_packages <- function(file) {
  lines <- read_lines(file)
  
  pkgs_library <- str_match(lines, "^\\s*library\\(([^\\)]+)\\)")[, 2]
  pkgs_require <- str_match(lines, "^\\s*require\\(([^\\)]+)\\)")[, 2]
  
  pkgs <- c(pkgs_library, pkgs_require)
  pkgs <- pkgs[!is.na(pkgs)]
  pkgs <- str_replace_all(pkgs, "\"|'", "")
  pkgs <- str_trim(pkgs)
  
  tibble(
    script = path_file(file),
    package = pkgs
  )
}

packages_used <- map_dfr(r_scripts, extract_packages) %>%
  distinct() %>%
  arrange(package, script)

packages_summary <- packages_used %>%
  count(package, name = "n_scripts") %>%
  arrange(package)

write_csv(packages_used, file.path(repro_docs_dir, "packages_by_script.csv"))
write_csv(packages_summary, file.path(repro_docs_dir, "packages_required_summary.csv"))

# -----------------------------
# 5. Check package installation
# -----------------------------
package_check <- packages_summary %>%
  mutate(
    installed = map_lgl(package, ~ requireNamespace(.x, quietly = TRUE))
  )

write_csv(package_check, file.path(repro_docs_dir, "package_installation_check.csv"))

# -----------------------------
# 6. Detect hard-coded file paths
# -----------------------------
path_check <- map_dfr(r_scripts, function(f) {
  lines <- read_lines(f)
  
  suspicious <- lines[
    str_detect(lines, "D:/|C:/|setwd\\(|file\\.path\\(")
  ]
  
  tibble(
    script = path_file(f),
    line_number = which(str_detect(lines, "D:/|C:/|setwd\\(|file\\.path\\(")),
    line_text = suspicious
  )
})

write_csv(path_check, file.path(repro_docs_dir, "path_usage_check.csv"))

# -----------------------------
# 7. Detect output files mentioned in scripts
# -----------------------------
output_patterns <- map_dfr(r_scripts, function(f) {
  lines <- read_lines(f)
  
  output_lines <- lines[
    str_detect(lines, "write_csv|write\\.csv|ggsave|saveRDS|writeLines|capture\\.output")
  ]
  
  tibble(
    script = path_file(f),
    line_number = which(str_detect(lines, "write_csv|write\\.csv|ggsave|saveRDS|writeLines|capture\\.output")),
    line_text = output_lines
  )
})

write_csv(output_patterns, file.path(repro_docs_dir, "output_files_detected.csv"))

# -----------------------------
# 8. Copy scripts into reproducibility package
# -----------------------------
file_copy(r_scripts, repro_scripts_dir, overwrite = TRUE)

# -----------------------------
# 9. Copy important processed datasets
# -----------------------------
important_data <- c(
  "panel_final.csv",
  "panel_merged_raw.csv",
  "internet_users_h.csv",
  "ai_readiness_h.csv",
  "green_bonds_h.csv",
  "oecd_climate_finance_h.csv",
  "wgi_h.csv",
  "fin_depth_h.csv",
  "gdp_pc_h.csv",
  "population_h.csv",
  "trade_pct_gdp_h.csv",
  "co2_h.csv"
)

existing_data <- file.path(processed_dir, important_data)
existing_data <- existing_data[file.exists(existing_data)]

file_copy(existing_data, repro_data_dir, overwrite = TRUE)

# -----------------------------
# 10. Copy final tables and figures
# -----------------------------
final_results_dir <- file.path(results_dir, "final_africa_benchmark")

if (dir_exists(final_results_dir)) {
  dir_copy(final_results_dir, file.path(repro_results_dir, "final_africa_benchmark"), overwrite = TRUE)
}

# -----------------------------
# 11. Create one combined master script
# -----------------------------
combined_file <- file.path(repro_scripts_dir, "00_MASTER_ALL_SCRIPTS_COMBINED.R")

header <- c(
  "# ============================================================",
  "# 00_MASTER_ALL_SCRIPTS_COMBINED.R",
  "# Combined reproducibility script",
  "# Generated automatically by 32_prepare_reproducibility_package.R",
  "# ============================================================",
  "",
  "# IMPORTANT:",
  "# Run scripts step by step if full execution fails.",
  "# Some scripts depend on outputs generated by earlier scripts.",
  "",
  ""
)

write_lines(header, combined_file)

for (f in r_scripts) {
  script_header <- c(
    "",
    "",
    "# ============================================================",
    paste0("# START SCRIPT: ", path_file(f)),
    "# ============================================================",
    ""
  )
  
  script_body <- read_lines(f)
  
  script_footer <- c(
    "",
    "# ============================================================",
    paste0("# END SCRIPT: ", path_file(f)),
    "# ============================================================",
    ""
  )
  
  write_lines(c(script_header, script_body, script_footer), combined_file, append = TRUE)
}

# -----------------------------
# 12. Create package README
# -----------------------------
readme <- c(
  "# Reproducibility Package",
  "",
  "This folder contains the R scripts, processed data, selected outputs, and documentation required to reproduce the analysis.",
  "",
  "## Main folders",
  "",
  "R_scripts: contains all R scripts used in the analysis.",
  "data_processed: contains cleaned and harmonized datasets used for model estimation.",
  "selected_results: contains final tables and figures used in the manuscript.",
  "documentation: contains script audit files, package list, syntax checks, and path checks.",
  "",
  "## Recommended execution order",
  "",
  "Run scripts in numerical order from 01 to 32.",
  "",
  "The main final analysis script is:",
  "31_africa_panel_canada_china_benchmark.R",
  "",
  "The combined script is:",
  "R_scripts/00_MASTER_ALL_SCRIPTS_COMBINED.R",
  "",
  "## Notes",
  "",
  "The analysis uses public datasets from the World Bank, OECD, Climate Bonds Initiative, and AI readiness sources.",
  "Raw data may need to be downloaded separately if not included due to redistribution restrictions.",
  "Processed datasets are included for reproducibility of the reported results.",
  "",
  "## Contact",
  "",
  "For questions about the reproducibility package, contact the corresponding author."
)

write_lines(readme, file.path(repro_dir, "README.md"))

# -----------------------------
# 13. Create run order file
# -----------------------------
run_order <- script_index %>%
  mutate(
    recommended_order = script_number,
    note = case_when(
      str_detect(script_name, "^31_") ~ "Final paper analysis script",
      str_detect(script_name, "^32_") ~ "Reproducibility packaging script",
      TRUE ~ "Run in numerical order"
    )
  )

write_csv(run_order, file.path(repro_docs_dir, "recommended_run_order.csv"))

# -----------------------------
# 14. Create final report summary
# -----------------------------
report <- c(
  "REPRODUCIBILITY PACKAGE REPORT",
  "==============================",
  "",
  paste0("Base directory: ", base_dir),
  paste0("Scripts found: ", length(r_scripts)),
  paste0("Scripts with valid syntax: ", sum(syntax_check$syntax_ok)),
  paste0("Scripts with syntax errors: ", sum(!syntax_check$syntax_ok)),
  paste0("Unique packages detected: ", nrow(packages_summary)),
  paste0("Processed datasets copied: ", length(existing_data)),
  "",
  "Important output files:",
  paste0("Combined script: ", combined_file),
  paste0("Documentation folder: ", repro_docs_dir),
  paste0("Reproducibility package folder: ", repro_dir),
  "",
  "Check these files before online release:",
  "1. documentation/script_syntax_check.csv",
  "2. documentation/package_installation_check.csv",
  "3. documentation/path_usage_check.csv",
  "4. documentation/output_files_detected.csv",
  "5. documentation/recommended_run_order.csv"
)

write_lines(report, file.path(repro_docs_dir, "REPRODUCIBILITY_REPORT.txt"))

# -----------------------------
# 15. Console summary
# -----------------------------
cat("\n============================================================\n")
cat("Reproducibility package created successfully.\n")
cat("Folder:\n", repro_dir, "\n\n")
cat("Scripts checked:", length(r_scripts), "\n")
cat("Syntax OK:", sum(syntax_check$syntax_ok), "\n")
cat("Syntax errors:", sum(!syntax_check$syntax_ok), "\n")
cat("Unique packages:", nrow(packages_summary), "\n")
cat("Processed datasets copied:", length(existing_data), "\n")
cat("\nCheck documentation folder before uploading online.\n")
cat("============================================================\n")