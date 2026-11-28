# Q4: 2SLS estimates

library(dplyr)
library(AER)
library(sandwich)
library(lmtest)

if (!exists("analysis") || !exists("parents")) {
  source("code/01_clean_employment.R")
}

dir.create("output", showWarnings = FALSE)

mom_dat <- parents %>%
  filter(parent_type == "Mother", !is.na(employed))

pop_dat <- parents %>%
  filter(parent_type == "Father", !is.na(employed))

fit_iv <- function(dat) {
  # Age 36 indicators are redundant with census year and birth year.
  # Keep these observations but combine age 36 with the reference category.
  dat$age_factor <- factor(ifelse(dat$age == 36, 18, dat$age))
  
  m <- ivreg(
    employed ~ yrschool + female * (
      age_factor + birth_year + factor(year) + factor(bpl1_bw)
    ) |
      reform + female * (
        age_factor + birth_year + factor(year) + factor(bpl1_bw)
      ),
    data = dat
  )
  
  vc <- vcovHC(m, type = "HC1")
  s <- coeftest(m, vcov. = vc)
  b <- coef(m)[["yrschool"]]
  se <- s["yrschool", "Std. Error"]
  
  data.frame(
    coef = b,
    se = se,
    ci_low = b - 1.96 * se,
    ci_high = b + 1.96 * se,
    p_value = s["yrschool", 4],
    n = nobs(m)
  )
}

iv_results <- bind_rows(
  fit_iv(mom_dat) %>% mutate(parent = "Mother"),
  fit_iv(pop_dat) %>% mutate(parent = "Father")
) %>%
  select(parent, everything())

print(iv_results)

write.csv(
  iv_results,
  "output/iv_results.csv",
  row.names = FALSE
)