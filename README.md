# Reproducibility Package

This folder contains the R scripts, processed data, selected outputs, and documentation required to reproduce the analysis.

## Main folders

R_scripts: contains all R scripts used in the analysis.
data_processed: contains cleaned and harmonized datasets used for model estimation.
selected_results: contains final tables and figures used in the manuscript.
documentation: contains script audit files, package list, syntax checks, and path checks.

## Recommended execution order

Run scripts in numerical order from 01 to 32.

The main final analysis script is:
31_africa_panel_canada_china_benchmark.R

The combined script is:
R_scripts/00_MASTER_ALL_SCRIPTS_COMBINED.R

## Notes

The analysis uses public datasets from the World Bank, OECD, Climate Bonds Initiative, and AI readiness sources.
Raw data may need to be downloaded separately if not included due to redistribution restrictions.
Processed datasets are included for reproducibility of the reported results.

## Contact

For questions about the reproducibility package, contact the corresponding author.
