# Q6: Clustered inference and census-year sensitivity

library(dplyr)
library(AER)
library(sandwich)
library(lmtest)

if (!exists("analysis") || !exists("parents")) {
  source("code/01_clean_employment.R")
}

dir.create("output", showWarnings = FALSE)

parents <- parents %>%
  mutate(
    hh_id = paste(sample, serial, sep = "_"),
    age_factor = factor(ifelse(age == 36, 18, age))
  )

rhs <- paste(
  "female * (age_factor + birth_year +",
  "factor(year) + factor(bpl1_bw))"
)

rhs_year <- "female * (age + I(age^2) + factor(bpl1_bw))"

mom_dat <- parents %>%
  filter(parent_type == "Mother", !is.na(employed))

pop_dat <- parents %>%
  filter(parent_type == "Father", !is.na(employed))

fit_mod <- function(dat, mod, rhs, outcome = "employed") {
  if (mod == "OLS") {
    f <- as.formula(paste(outcome, "~ yrschool +", rhs))
  } else if (mod == "ITT") {
    f <- as.formula(paste(outcome, "~ reform +", rhs))
  } else {
    f <- as.formula(paste(
      outcome, "~ yrschool +", rhs, "| reform +", rhs
    ))
  }
  
  if (mod == "2SLS") {
    m <- ivreg(f, data = dat)
  } else {
    m <- lm(f, data = dat)
  }
  
  if (any(is.na(coef(m)))) {
    stop("The model contains unidentified coefficients.")
  }
  
  m
}

get_res <- function(m, mod, vc) {
  term <- if (mod == "ITT") "reform" else "yrschool"
  s <- coeftest(m, vcov. = vc)
  b <- coef(m)[[term]]
  se <- s[term, "Std. Error"]
  
  data.frame(
    se_type = "Household cluster",
    coef = b,
    se = se,
    ci_low = b - 1.96 * se,
    ci_high = b + 1.96 * se,
    p_value = s[term, 4],
    n = nobs(m)
  )
}

run_cluster <- function(
    dat, parent, sample_group, rhs,
    outcome = "employed",
    mods = c("OLS", "ITT", "2SLS")) {
  
  bind_rows(lapply(mods, function(mod) {
    m <- fit_mod(dat, mod, rhs, outcome)
    stopifnot(nobs(m) == nrow(dat))
    
    vc <- vcovCL(
      m,
      cluster = dat$hh_id,
      type = "HC1"
    )
    
    z <- get_res(m, mod, vc)
    z$parent <- parent
    z$sample_group <- sample_group
    z$outcome <- outcome
    z$model <- mod
    z$n_households <- length(unique(dat$hh_id))
    z$first_stage_f <- NA_real_
    
    if (mod == "2SLS") {
      fm <- lm(
        as.formula(paste("yrschool ~ reform +", rhs)),
        data = dat
      )
      
      stopifnot(nobs(fm) == nrow(dat))
      
      fv <- vcovCL(
        fm,
        cluster = dat$hh_id,
        type = "HC1"
      )
      
      fs <- coeftest(fm, vcov. = fv)
      z$first_stage_f <- fs["reform", "t value"]^2
    }
    
    z %>%
      select(
        parent, sample_group, outcome, model,
        everything()
      )
  }))
}

main_cluster <- bind_rows(
  run_cluster(mom_dat, "Mother", "Full sample", rhs),
  run_cluster(pop_dat, "Father", "Full sample", rhs)
)

year_results <- bind_rows(lapply(c(2001, 2011), function(y) {
  bind_rows(
    run_cluster(
      mom_dat %>% filter(year == y),
      "Mother",
      paste0("Census ", y),
      rhs_year
    ),
    run_cluster(
      pop_dat %>% filter(year == y),
      "Father",
      paste0("Census ", y),
      rhs_year
    )
  )
}))

secondary_cluster <- bind_rows(
  lapply(c("unemployed", "inactive"), function(out) {
    bind_rows(
      run_cluster(
        mom_dat, "Mother", "Full sample", rhs,
        outcome = out,
        mods = c("ITT", "2SLS")
      ),
      run_cluster(
        pop_dat, "Father", "Full sample", rhs,
        outcome = out,
        mods = c("ITT", "2SLS")
      )
    )
  })
)

write.csv(
  main_cluster,
  "output/robust_main_cluster.csv",
  row.names = FALSE
)

write.csv(
  year_results,
  "output/robust_by_year.csv",
  row.names = FALSE
)

write.csv(
  secondary_cluster,
  "output/robust_secondary_cluster.csv",
  row.names = FALSE
)

print(main_cluster)
print(year_results)
print(secondary_cluster)