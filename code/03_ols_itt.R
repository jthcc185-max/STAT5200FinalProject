# Q3: OLS and ITT estimates

library(dplyr)
library(sandwich)
library(lmtest)

if (!exists("analysis") || !exists("parents")) {
  source("code/01_clean_employment.R")
}

mom_dat <- parents %>%
  filter(parent_type == "Mother", !is.na(employed))

pop_dat <- parents %>%
  filter(parent_type == "Father", !is.na(employed))

fit_ols <- function(dat) {
  m <- lm(
    employed ~ yrschool + female * (
      factor(age) + birth_year + factor(year) + factor(bpl1_bw)
    ),
    data = dat
  )
  vc <- vcovHC(m, type = "HC1")
  s <- coeftest(m, vcov. = vc)
  
  data.frame(
    coef = coef(m)["yrschool"],
    se = s["yrschool", "Std. Error"],
    ci_low = s["yrschool", 1] - 1.96 * s["yrschool", 2],
    ci_high = s["yrschool", 1] + 1.96 * s["yrschool", 2],
    p_value = s["yrschool", "Pr(>|t|)"],
    n = nobs(m)
  )
}

fit_itt <- function(dat) {
  m <- lm(
    employed ~ reform + female * (
      factor(age) + birth_year + factor(year) + factor(bpl1_bw)
    ),
    data = dat
  )
  vc <- vcovHC(m, type = "HC1")
  s <- coeftest(m, vcov. = vc)
  
  data.frame(
    coef = coef(m)["reform"],
    se = s["reform", "Std. Error"],
    ci_low = s["reform", 1] - 1.96 * s["reform", 2],
    ci_high = s["reform", 1] + 1.96 * s["reform", 2],
    p_value = s["reform", "Pr(>|t|)"],
    n = nobs(m)
  )
}

ols_results <- bind_rows(
  fit_ols(mom_dat) %>% mutate(parent = "Mother"),
  fit_ols(pop_dat) %>% mutate(parent = "Father")
) %>%
  select(parent, everything())

itt_results <- bind_rows(
  fit_itt(mom_dat) %>% mutate(parent = "Mother"),
  fit_itt(pop_dat) %>% mutate(parent = "Father")
) %>%
  select(parent, everything())

cat("OLS: coefficient = change in employment probability per school year\n")
print(ols_results)

cat("\nITT: coefficient = employment difference for reform-exposed cohorts\n")
print(itt_results)

write.csv(
  ols_results,
  "output/ols_employment.csv",
  row.names = FALSE
)

write.csv(
  itt_results,
  "output/itt_employment.csv",
  row.names = FALSE
)