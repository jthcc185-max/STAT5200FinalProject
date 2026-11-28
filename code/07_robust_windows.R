# Q6b: corrected cohort windows

library(dplyr)
library(AER)
library(sandwich)
library(lmtest)

if (!exists("analysis") || !exists("parents")) {
  source("code/01_clean_employment.R")
}

dir.create("output", showWarnings = FALSE)

parents <- parents %>%
  mutate(hh_id = paste(sample, serial, sep = "_"))

mom_dat <- parents %>%
  filter(parent_type == "Mother", !is.na(employed))

pop_dat <- parents %>%
  filter(parent_type == "Father", !is.na(employed))

rhs_window <- paste(
  "female * (birth_year + factor(year) +",
  "factor(bpl1_bw))"
)

get_res <- function(m, mod, vc) {
  term <- if (mod == "ITT") "reform" else "yrschool"
  s <- coeftest(m, vcov. = vc)
  b <- as.numeric(coef(m)[term])
  se <- as.numeric(s[term, 2])
  
  data.frame(
    coef = b,
    se = se,
    ci_low = b - 1.96 * se,
    ci_high = b + 1.96 * se,
    p_value = as.numeric(s[term, 4]),
    n = nobs(m)
  )
}

run_window <- function(dat, parent, w) {
  d <- dat %>%
    filter(
      birth_year >= 1981 - w,
      birth_year <= 1980 + w
    )
  
  x0 <- model.matrix(
    as.formula(paste("~", rhs_window)),
    data = d
  )
  
  x1 <- model.matrix(
    as.formula(paste("~ reform +", rhs_window)),
    data = d
  )
  
  rank_controls <- qr(x0)$rank
  rank_with_reform <- qr(x1)$rank
  rank_added <- rank_with_reform - rank_controls
  
  if (rank_added != 1) {
    stop("Reform is collinear with the controls.")
  }
  
  fm <- lm(
    as.formula(paste(
      "yrschool ~ reform +", rhs_window
    )),
    data = d
  )
  
  fv <- vcovCL(
    fm,
    cluster = d$hh_id,
    type = "HC1"
  )
  
  fs <- coeftest(fm, vcov. = fv)
  first_stage_f <- as.numeric(
    fs["reform", "t value"]^2
  )
  
  z <- bind_rows(lapply(c("OLS", "ITT", "2SLS"), function(mod) {
    if (mod == "OLS") {
      f <- as.formula(paste(
        "employed ~ yrschool +", rhs_window
      ))
    } else if (mod == "ITT") {
      f <- as.formula(paste(
        "employed ~ reform +", rhs_window
      ))
    } else {
      f <- as.formula(paste(
        "employed ~ yrschool +", rhs_window,
        "| reform +", rhs_window
      ))
    }
    
    if (mod == "2SLS") {
      m <- ivreg(f, data = d)
    } else {
      m <- lm(f, data = d)
    }
    
    stopifnot(nobs(m) == nrow(d))
    
    vc <- vcovCL(
      m,
      cluster = d$hh_id,
      type = "HC1"
    )
    
    out <- get_res(m, mod, vc)
    out$model <- mod
    out
  }))
  
  z$parent <- parent
  z$sample_group <- paste0("Window +/-", w, " years")
  z$n_households <- length(unique(d$hh_id))
  z$first_stage_f <- ifelse(
    z$model == "2SLS",
    first_stage_f,
    NA_real_
  )
  
  rank_out <- data.frame(
    parent = parent,
    sample_group = paste0("Window +/-", w, " years"),
    n = nrow(d),
    rank_controls = rank_controls,
    rank_with_reform = rank_with_reform,
    rank_added = rank_added
  )
  
  list(results = z, rank_check = rank_out)
}

window_list <- list(
  run_window(mom_dat, "Mother", 3),
  run_window(pop_dat, "Father", 3),
  run_window(mom_dat, "Mother", 5),
  run_window(pop_dat, "Father", 5)
)

window_results_fixed <- bind_rows(
  lapply(window_list, function(x) x$results)
) %>%
  select(
    parent, sample_group, model, coef, se,
    ci_low, ci_high, p_value, n,
    n_households, first_stage_f
  )

rank_check <- bind_rows(
  lapply(window_list, function(x) x$rank_check)
)

write.csv(
  window_results_fixed,
  "output/robust_windows_corrected.csv",
  row.names = FALSE
)

write.csv(
  rank_check,
  "output/window_rank_check.csv",
  row.names = FALSE
)

print(window_results_fixed)
print(rank_check)