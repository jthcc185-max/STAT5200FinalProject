# Q1: clean parental employment outcomes

library(ipumsr)
library(dplyr)
library(haven)

xml_file <- "../STAT5200Replication/data/raw/ipumsi_00001.xml"
dat_file <- "../STAT5200Replication/data/raw/ipumsi_00001.dat.gz"

ddi <- read_ipums_ddi(xml_file)

raw <- read_ipums_micro(
  ddi,
  data_file = dat_file
)
persons <- raw %>%
  mutate(across(everything(), ~ as.numeric(zap_labels(.x)))) %>%
  rename_with(tolower) %>%
  mutate(
    birth_year = year - age,
    female = if_else(sex %in% c(1, 2), as.numeric(sex == 2), NA_real_),
    yrschool = if_else(yrschool <= 18, yrschool, NA_real_),
    mother_alive = case_when(
      mortmot == 1 ~ 1,
      mortmot == 2 ~ 0,
      TRUE ~ NA_real_
    ),
    father_alive = case_when(
      mortfat == 1 ~ 1,
      mortfat == 2 ~ 0,
      TRUE ~ NA_real_
    )
  )

analysis <- persons %>%
  filter(
    citizen %in% c(1, 2),
    nativity == 1,
    age >= 18,
    birth_year >= 1975
  ) %>%
  mutate(reform = as.numeric(birth_year > 1980)) %>%
  filter(
    !is.na(yrschool),
    !is.na(mother_alive),
    !is.na(father_alive),
    !is.na(female),
    !is.na(bpl1_bw)
  )

stopifnot(nrow(analysis) == 89721)

parent_vars <- persons %>%
  select(
    sample, serial, pernum,
    age, sex, yrschool, empstat, empstatd, labforce
  )

mothers <- parent_vars %>%
  rename_with(~ paste0("mom_", .x), -c(sample, serial, pernum))

fathers <- parent_vars %>%
  rename_with(~ paste0("pop_", .x), -c(sample, serial, pernum))

linked <- analysis %>%
  left_join(
    mothers,
    by = c("sample", "serial", "momloc" = "pernum")
  ) %>%
  left_join(
    fathers,
    by = c("sample", "serial", "poploc" = "pernum")
  )

mother_sample <- linked %>%
  filter(momloc > 0, momloc < 50, mother_alive == 1) %>%
  mutate(
    parent_type = "Mother",
    parent_empstat = mom_empstat,
    parent_empstatd = mom_empstatd,
    parent_labforce = mom_labforce,
    parent_age = if_else(mom_age <= 94, mom_age, NA_real_),
    parent_yrschool = if_else(
      mom_yrschool <= 18, mom_yrschool, NA_real_
    )
  )

father_sample <- linked %>%
  filter(poploc > 0, poploc < 50, father_alive == 1) %>%
  mutate(
    parent_type = "Father",
    parent_empstat = pop_empstat,
    parent_empstatd = pop_empstatd,
    parent_labforce = pop_labforce,
    parent_age = if_else(pop_age <= 94, pop_age, NA_real_),
    parent_yrschool = if_else(
      pop_yrschool <= 18, pop_yrschool, NA_real_
    )
  )

parents <- bind_rows(mother_sample, father_sample) %>%
  mutate(
    employed = case_when(
      parent_empstat == 1 ~ 1,
      parent_empstat %in% c(2, 3) ~ 0,
      TRUE ~ NA_real_
    ),
    unemployed = case_when(
      parent_empstat == 2 ~ 1,
      parent_empstat %in% c(1, 3) ~ 0,
      TRUE ~ NA_real_
    ),
    inactive = case_when(
      parent_empstat == 3 ~ 1,
      parent_empstat %in% c(1, 2) ~ 0,
      TRUE ~ NA_real_
    ),
    lfp = case_when(
      parent_labforce == 2 ~ 1,
      parent_labforce == 1 ~ 0,
      TRUE ~ NA_real_
    )
  )

stopifnot(
  sum(!is.na(parents$employed[parents$parent_type == "Mother"])) == 26702,
  sum(!is.na(parents$employed[parents$parent_type == "Father"])) == 12585
)

child_desc <- analysis %>%
  group_by(year, reform) %>%
  summarise(
    n = n(),
    mean_yrschool = mean(yrschool),
    sd_yrschool = sd(yrschool),
    atleast10 = mean(yrschool >= 10),
    female = mean(female),
    .groups = "drop"
  )

parent_desc <- parents %>%
  group_by(parent_type, year, reform) %>%
  summarise(
    linked_n = n(),
    valid_n = sum(!is.na(employed)),
    missing_n = sum(is.na(employed)),
    employed = mean(employed, na.rm = TRUE),
    unemployed = mean(unemployed, na.rm = TRUE),
    inactive = mean(inactive, na.rm = TRUE),
    lfp = mean(lfp, na.rm = TRUE),
    parent_age = mean(parent_age, na.rm = TRUE),
    parent_yrschool = mean(parent_yrschool, na.rm = TRUE),
    .groups = "drop"
  )

print(child_desc)
print(parent_desc)

dir.create("output", showWarnings = FALSE)

write.csv(
  child_desc,
  "output/child_descriptives.csv",
  row.names = FALSE
)

write.csv(
  parent_desc,
  "output/parent_descriptives.csv",
  row.names = FALSE
)

cat("Child sample:", nrow(analysis), "\n")
cat(
  "Valid mother employment outcomes:",
  sum(mother_sample$parent_empstat %in% c(1, 2, 3)),
  "\n"
)
cat(
  "Valid father employment outcomes:",
  sum(father_sample$parent_empstat %in% c(1, 2, 3)),
  "\n"
)