# STAT 5200 Final Project

## Intergenerational Spillovers of Education Reform: A 2SLS Analysis of Botswana Census Microdata

This repository contains the R code and aggregate results for my STAT 5200 final project. The project examines the relationship between adult children's schooling and the employment of their surviving, co-resident parents in Botswana.

The empirical design builds on Ludwig et al. (2021) and uses the 1996 Botswana education reform. Reform exposure is defined by whether an adult child was born after 1980. The analysis uses the 2001 and 2011 Botswana Population and Housing Censuses from IPUMS International.

The main outcome is parental employment. Unemployment and labor-market inactivity are examined as secondary outcomes. Mothers and fathers are analyzed separately.

## Repository structure

```text
code/
  01_clean_employment.R
  02_first_stage.R
  03_ols_itt.R
  04_2sls.R
  05_secondary_outcomes.R
  06_robustness.R
  07_robust_windows.R
  08_report_tables.R

output/
  report_main_results.csv
  report_secondary_results.csv
  report_year_sensitivity.csv
  report_window_sensitivity.csv


report/
  main.tex
  references.bib
  STAT5200 Final Project Tianhao JIN.pdf
```
The CSV files contain aggregate regression results only. They do not contain person-level or household-level microdata.


## Data access and privacy

The analysis uses restricted-use IPUMS International microdata. The raw data are not included in this repository and must not be uploaded or redistributed.

Researchers who want to reproduce the analysis must obtain their own IPUMS International access and download the corresponding Botswana census extract.

The cleaning script requires these two local files:

```text
ipumsi_00001.xml
ipumsi_00001.dat.gz
```

Before running the code, open `code/01_clean_employment.R` and edit the following lines near the top so that they point to the files on your own computer:

```r
xml_file &lt;- "path/to/ipumsi_00001.xml"
dat_file &lt;- "path/to/ipumsi_00001.dat.gz"
```

For example:

```r
xml_file &lt;- "data/raw/ipumsi_00001.xml"
dat_file &lt;- "data/raw/ipumsi_00001.dat.gz"
```

The local `data/` directory is excluded by `.gitignore`. Raw IPUMS files and saved analysis samples must remain outside the public repository.

## Software requirements

The analysis was conducted using R 4.6.1 and the following packages:

```r
install.packages(c(
  "ipumsr",
  "dplyr",
  "AER",
  "sandwich",
  "lmtest"
))
```

## Reproducing the analysis

Set the R working directory to the root directory of this repository. Then run the scripts in the following order:

```r
source("code/01_clean_employment.R")
source("code/02_first_stage.R")
source("code/03_ols_itt.R")
source("code/04_2sls.R")
source("code/05_secondary_outcomes.R")
source("code/06_robustness.R")
source("code/07_robust_windows.R")
source("code/08_report_tables.R")
```

The first script reads and cleans the raw data. The remaining scripts use the cleaned objects already loaded in the R session when those objects are available.

A complete run may take several minutes because the models include multiple fixed effects, instrumental-variable regressions, and household-clustered covariance estimation.

The final report tables can also be inspected directly in `output/` without rerunning the analysis.

## Script descriptions

1. `01_clean_employment.R`: cleans the census data, links co-resident mothers and fathers, and constructs parental labor-market outcomes.
2. `02_first_stage.R`: estimates the relationship between reform exposure and children's years of schooling.
3. `03_ols_itt.R`: estimates the OLS and ITT models for parental employment.
4. `04_2sls.R`: estimates the employment 2SLS models using reform exposure as the instrument for schooling.
5. `05_secondary_outcomes.R`: estimates ITT and 2SLS models for unemployment and labor-market inactivity.
6. `06_robustness.R`: produces household-clustered inference and census-year sensitivity results.
7. `07_robust_windows.R`: estimates the corrected three-year and five-year birth-cohort window specifications and checks the rank of the controls.
8. `08_report_tables.R`: converts the saved regression results into the final aggregate report tables.

## Estimation and interpretation

The project estimates OLS, first-stage, ITT, and 2SLS models. The primary inference uses heteroskedasticity-robust standard errors clustered at the household level.

The OLS estimates show a positive conditional association between children's schooling and parental employment. The pooled ITT and 2SLS estimates are not statistically significant at the 5 percent level. These results do not establish that the causal effect is zero.

Several census-year and narrow-cohort-window specifications have very weak first stages. Their 2SLS coefficients are therefore reported for transparency but are not substantively interpreted.

The analysis applies only to surviving parents who co-reside with an adult child included in the analysis sample. It does not necessarily generalize to all parents in Botswana.
