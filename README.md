# ECO634_AU_Winter_2026_Project
# Impact of COVID-19 on Indian State Capital Expenditure

This repository contains the full analytical pipeline—from raw data extraction to econometric modeling and the final report—used to study the impact of the COVID-19 pandemic on state-level fiscal health and capital expenditure in India.

- **Portfolio:** [Academic Projects — Srijayalakshmi Venkatesh](https://srijayalakshmi.github.io/academic_projects.html)
- **Final Report:** [Project Report (PDF)](Project%20Report.pdf)

## Repository Structure

- `Course Outline/`: Course syllabus and reference materials for ECO 634: Public Economics (Ahmedabad University).
- `R Extraction/`: Automated scripts for collecting fiscal indicators from PDF reports and web pages:
  - `data_extraction_rbi_3.R`: Uses `pdftools` to extract GSDP and population growth data from RBI *State Finances: A Study of Budgets* reports (2018–2025).
  - `data_extraction_prs.R`: Scrapes state-wise fiscal indicators (Revenue Expenditure, Capital Expenditure, and Fiscal Deficit) from PRS Legislative Research.
  - `data_extraction_prs_debt.R`: Targets and cleans outstanding debt data as a percentage of GSDP across state budget reports.
- `STATA Analysis/`: Core econometric and visualization workflow:
  - `ECO634_analysis.do`: Standardizes state names, merges RBI GSDP data with PRS fiscal panels, constructs revenue/expenditure shares and "Actuals" vs. "Budget Estimates" indicators, estimates fixed-effects models (year-wise effects and post-2021 trends), exports LaTeX tables via `estout`, and generates Fiscal Deficit (% of GSDP) trend plots for selected states (Maharashtra, Tamil Nadu, UP, etc.).
- `Project Report.pdf`: Compiled project report presenting the empirical findings and discussion.

## Setup & Requirements

### Software
- **R (v4.0+)**: `tidyverse`, `pdftools`, `rvest`, `stringr`
- **Stata (v16+)**: `estout` (for LaTeX table exports)

### Configuration
> **Note on File Paths:** The scripts contain local directory paths (for example, `D:/Srijayalakshmi/...`). To reproduce the results locally:
> 1. Update the `cd` and `import` paths in `STATA Analysis/ECO634_analysis.do`.
> 2. Update the `rbi_folder` and `OUT_PATH` variables in the `R Extraction/` scripts to point to your local directories.

## Execution Workflow
1. **Extraction**: Run the scripts in `R Extraction/` to generate intermediate panel files (`prs_state_panel.csv`, `prs_state_debt.csv`).
2. **Analysis**: Run `STATA Analysis/ECO634_analysis.do` to clean the merged panel, estimate the fixed-effects models, and produce regression tables and charts for the report.

## Data Sources
- **Reserve Bank of India (RBI)**: *State Finances: A Study of Budgets* (Editions 2018–19 to 2024–25)
- **PRS Legislative Research**: State Budget Analysis reports
