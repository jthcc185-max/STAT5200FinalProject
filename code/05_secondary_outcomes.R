# Q5: Secondary outcomes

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

fit_secondary <- function(dat, outcome) {
  # Combine the redundant age 36 indicators with the reference category.
  dat$age_factor <- factor(ifelse(dat$age == 36, 18, dat$age))
  
  controls <- paste(
    "female * (age_factor + birth_year +",
    "factor(year) + factor(bpl1_bw))"
  )
  
  f_itt <- as.formula(
    paste(outcome, "~ reform +", controls)
  )
  
  f_iv <- as.formula(
    paste(outcome, "~ yrschool +", controls,
          "| reform +", controls)
  )
  
  m_itt <- lm(f_itt, data = dat)
  m_iv <- ivreg(f_iv, data = dat)
  
  s_itt <- coeftest(
    m_itt,
    vcov. = vcovHC(m_itt, type = "HC1")
  )
  
  s_iv <- coeftest(
    m_iv,
    vcov. = vcovHC(m_iv, type = "HC1")
  )
  
  b_itt <- coef(m_itt)[["reform"]]
  se_itt <- s_itt["reform", "Std. Error"]
  
  b_iv <- coef(m_iv)[["yrschool"]]
  se_iv <- s_iv["yrschool", "Std. Error"]
  
  data.frame(
    itt_coef = b_itt,
    itt_se = se_itt,
    itt_ci_low = b_itt - 1.96 * se_itt,
    itt_ci_high = b_itt + 1.96 * se_itt,
    itt_p_value = s_itt["reform", 4],
    iv_coef = b_iv,
    iv_se = se_iv,
    iv_ci_low = b_iv - 1.96 * se_iv,
    iv_ci_high = b_iv + 1.96 * se_iv,
    iv_p_value = s_iv["yrschool", 4],
    n = nobs(m_itt)
  )
}

secondary_results <- bind_rows(
  fit_secondary(mom_dat, "unemployed") %>%
    mutate(parent = "Mother", outcome = "unemployed"),
  fit_secondary(mom_dat, "inactive") %>%
    mutate(parent = "Mother", outcome = "inactive"),
  fit_secondary(pop_dat, "unemployed") %>%
    mutate(parent = "Father", outcome = "unemployed"),
  fit_secondary(pop_dat, "inactive") %>%
    mutate(parent = "Father", outcome = "inactive")
) %>%
  select(parent, outcome, everything())

print(secondary_results)

write.csv(
  secondary_results,
  "output/secondary_outcomes.csv",
  row.names = FALSE
)