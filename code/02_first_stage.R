# Q2: first-stage estimates

library(dplyr)
library(sandwich)
library(lmtest)

if (!exists("analysis") || !exists("parents")) {
  source("code/01_clean_employment.R")
}

dir.create("output", showWarnings = FALSE)

fit_fs <- function(dat) {
  m <- lm(
    yrschool ~ reform + female * (
      factor(age) + birth_year + factor(year) + factor(bpl1_bw)
    ),
    data = dat
  )
  vc <- vcovHC(m, type = "HC1")
  s <- coeftest(m, vcov. = vc)
  
  data.frame(
    reform_coef = coef(m)["reform"],
    reform_se = s["reform", "Std. Error"],
    ci_low = s["reform", 1] - 1.96 * s["reform", 2],
    ci_high = s["reform", 1] + 1.96 * s["reform", 2],
    f_stat = s["reform", "t value"]^2,
    n = nobs(m)
  )
}

mom_dat <- parents %>%
  filter(parent_type == "Mother", !is.na(employed))

pop_dat <- parents %>%
  filter(parent_type == "Father", !is.na(employed))

first_stage <- bind_rows(
  fit_fs(analysis) %>% mutate(sample = "All adult children"),
  fit_fs(mom_dat) %>% mutate(sample = "Co-resident mothers"),
  fit_fs(pop_dat) %>% mutate(sample = "Co-resident fathers")
) %>%
  select(sample, everything())

print(first_stage)

write.csv(
  first_stage,
  "output/first_stage.csv",
  row.names = FALSE
)