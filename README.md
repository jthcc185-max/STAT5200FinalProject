# Children's Education and Parental Employment in Botswana

This repository contains the code, aggregate results, and report for my STAT 5200 final project.

The project examines whether adult children's schooling is associated with the employment of their co-resident mothers and fathers in Botswana. It uses the 2001 and 2011 Botswana Population and Housing Census samples and estimates OLS, intention-to-treat, and two-stage least squares models. Exposure to the 1996 education reform is used as an instrument for children's years of schooling.

## Data

The data are obtained from IPUMS International. The microdata are not included in this repository because of IPUMS data-use conditions. Users must obtain their own Botswana census extracts through IPUMS International and update the local data paths in the cleaning script.

Only code, aggregate results, and the final report are included. No person-level records are distributed.

## Reproduction order

Run the R scripts in numerical order from the project working directory:

1. `01_clean_employment.R`
2. `02_first_stage.R`
3. `03_ols_itt.R`
4. `04_2sls.R`
5. `05_secondary_outcomes.R`
6. `06_robustness.R`
7. `07_robust_windows.R`
8. `08_report_tables.R`

The main results use heteroskedasticity-robust standard errors clustered by household. The corrected cohort-window results are stored in `robust_windows_corrected.csv`. The earlier `robust_windows.csv` is not used in the report because its age specification is collinear within the restricted cohort windows.

## Required R packages

- ipumsr
- dplyr
- haven
- AER
- sandwich
- lmtest

## Report

The report is written in LaTeX. The repository includes the LaTeX source, bibliography, compiled PDF, and aggregate CSV outputs.
