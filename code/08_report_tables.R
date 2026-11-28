# Prepare report tables

library(dplyr)

main <- read.csv("output/robust_main_cluster.csv")
secondary <- read.csv("output/robust_secondary_cluster.csv")
year_res <- read.csv("output/robust_by_year.csv")
window_res <- read.csv("output/robust_windows_corrected.csv")

if (!"outcome" %in% names(main)) {
  main$outcome <- "employed"
}

if (!"outcome" %in% names(year_res)) {
  year_res$outcome <- "employed"
}

if (!"outcome" %in% names(window_res)) {
  window_res$outcome <- "employed"
}

stopifnot(
  nrow(main) == 6,
  nrow(secondary) == 8,
  nrow(year_res) == 12,
  nrow(window_res) == 12,
  all(is.finite(window_res$coef)),
  all(main$outcome == "employed"),
  all(year_res$outcome == "employed"),
  all(window_res$outcome == "employed")
)

format_tab <- function(d) {
  d %>%
    mutate(
      estimand = if_else(
        model == "ITT",
        "Reform exposure",
        "Years of schooling"
      ),
      coefficient_pp = 100 * coef,
      se_pp = 100 * se,
      ci_low_pp = 100 * ci_low,
      ci_high_pp = 100 * ci_high,
      estimate_pp = sprintf(
        "%.3f (%.3f)",
        coefficient_pp,
        se_pp
      ),
      ci_pp = sprintf(
        "[%.3f, %.3f]",
        ci_low_pp,
        ci_high_pp
      ),
      p_report = if_else(
        p_value < 0.001,
        "<0.001",
        sprintf("%.3f", p_value)
      ),
      weak_iv = model == "2SLS" &
        !is.na(first_stage_f) &
        first_stage_f < 10
    ) %>%
    select(
      parent,
      sample_group,
      outcome,
      model,
      estimand,
      estimate_pp,
      ci_pp,
      p_report,
      coefficient_pp,
      se_pp,
      ci_low_pp,
      ci_high_pp,
      p_value,
      n,
      n_households,
      first_stage_f,
      weak_iv
    )
}

report_main <- format_tab(main)
report_secondary <- format_tab(secondary)
report_years <- format_tab(year_res)
report_windows <- format_tab(window_res)

write.csv(
  report_main,
  "output/report_main_results.csv",
  row.names = FALSE
)

write.csv(
  report_secondary,
  "output/report_secondary_results.csv",
  row.names = FALSE
)

write.csv(
  report_years,
  "output/report_year_sensitivity.csv",
  row.names = FALSE
)

write.csv(
  report_windows,
  "output/report_window_sensitivity.csv",
  row.names = FALSE
)

print(report_main)
print(report_secondary)
print(report_windows)