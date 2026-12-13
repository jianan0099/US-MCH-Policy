library(readr)
library(dplyr)
library(lavaan)
proj_dir <- "~/mch_policies"
data_file <- "data_df.csv"

raw_all <- read_csv(file.path(proj_dir, data_file), show_col_types = FALSE) %>%
  transmute(
    State = factor(State),
    Year  = as.integer(Year),
    policy_year = Year,
    dummy_2020_to_2022 = as.integer(Year >= 2020 & Year <= 2022),
    maternal_mortality          = maternal_mortality_raw,
    pregnancy_related_mortality = pregnancy_related_mortality_raw,
    infant_mortality            = infant_mortality_raw,
    abortion_access,
    family_planning_contraceptive_access,
    health_insurance_coverage_affordability,
    maternal_child_care_support,
    family_economic_security,
    structural = structural_black_aian
  )
stopifnot(!anyNA(raw_all))

lag_all <- raw_all %>%
  group_by(State) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(across(c(abortion_access, family_planning_contraceptive_access,
                  health_insurance_coverage_affordability, maternal_child_care_support,
                  family_economic_security), ~ dplyr::lag(.x)),
         policy_year = dplyr::lag(Year)) %>%
  ungroup() %>%
  filter(!is.na(policy_year))
stopifnot(!anyNA(lag_all), lag_all$policy_year == lag_all$Year - 1)


model_main <- '
  level: 1
    maternal_mortality          ~ t + dummy_2020_to_2022
    pregnancy_related_mortality ~ t + dummy_2020_to_2022
    infant_mortality            ~ t + dummy_2020_to_2022

    maternal_mortality ~~ pregnancy_related_mortality

  level: 2
    PolicyEnv_b =~ 1*abortion_b + fp_b + insurance_b + mcc_b + econ_b

    maternal_mortality          ~ PolicyEnv_b + struct_b
    pregnancy_related_mortality ~ PolicyEnv_b + struct_b
    infant_mortality            ~ PolicyEnv_b + struct_b

    PolicyEnv_b ~~ struct_b
'

model_drop_abortion <- '
  level: 1
    maternal_mortality          ~ t + dummy_2020_to_2022
    pregnancy_related_mortality ~ t + dummy_2020_to_2022
    infant_mortality            ~ t + dummy_2020_to_2022

    maternal_mortality ~~ pregnancy_related_mortality

  level: 2
    PolicyEnv_b =~ 1*fp_b + insurance_b + mcc_b + econ_b

    maternal_mortality          ~ PolicyEnv_b + struct_b
    pregnancy_related_mortality ~ PolicyEnv_b + struct_b
    infant_mortality            ~ PolicyEnv_b + struct_b

    PolicyEnv_b ~~ struct_b
'

model_drop_fp <- '
  level: 1
    maternal_mortality          ~ t + dummy_2020_to_2022
    pregnancy_related_mortality ~ t + dummy_2020_to_2022
    infant_mortality            ~ t + dummy_2020_to_2022

    maternal_mortality ~~ pregnancy_related_mortality

  level: 2
    PolicyEnv_b =~ 1*abortion_b + insurance_b + mcc_b + econ_b

    maternal_mortality          ~ PolicyEnv_b + struct_b
    pregnancy_related_mortality ~ PolicyEnv_b + struct_b
    infant_mortality            ~ PolicyEnv_b + struct_b

    PolicyEnv_b ~~ struct_b
'

model_drop_insurance <- '
  level: 1
    maternal_mortality          ~ t + dummy_2020_to_2022
    pregnancy_related_mortality ~ t + dummy_2020_to_2022
    infant_mortality            ~ t + dummy_2020_to_2022

    maternal_mortality ~~ pregnancy_related_mortality

  level: 2
    PolicyEnv_b =~ 1*abortion_b + fp_b + mcc_b + econ_b

    maternal_mortality          ~ PolicyEnv_b + struct_b
    pregnancy_related_mortality ~ PolicyEnv_b + struct_b
    infant_mortality            ~ PolicyEnv_b + struct_b

    PolicyEnv_b ~~ struct_b
'

model_drop_mcc <- '
  level: 1
    maternal_mortality          ~ t + dummy_2020_to_2022
    pregnancy_related_mortality ~ t + dummy_2020_to_2022
    infant_mortality            ~ t + dummy_2020_to_2022

    maternal_mortality ~~ pregnancy_related_mortality

  level: 2
    PolicyEnv_b =~ 1*abortion_b + fp_b + insurance_b + econ_b

    maternal_mortality          ~ PolicyEnv_b + struct_b
    pregnancy_related_mortality ~ PolicyEnv_b + struct_b
    infant_mortality            ~ PolicyEnv_b + struct_b

    PolicyEnv_b ~~ struct_b
'

model_drop_econ <- '
  level: 1
    maternal_mortality          ~ t + dummy_2020_to_2022
    pregnancy_related_mortality ~ t + dummy_2020_to_2022
    infant_mortality            ~ t + dummy_2020_to_2022

    maternal_mortality ~~ pregnancy_related_mortality

  level: 2
    PolicyEnv_b =~ 1*abortion_b + fp_b + insurance_b + mcc_b

    maternal_mortality          ~ PolicyEnv_b + struct_b
    pregnancy_related_mortality ~ PolicyEnv_b + struct_b
    infant_mortality            ~ PolicyEnv_b + struct_b

    PolicyEnv_b ~~ struct_b
'


run_sem <- function(label, start, end, model, data = raw_all) {
  message("==== ", label)

  raw_df <- data %>% filter(policy_year >= start, Year <= end) %>% mutate(t = Year - min(Year))
  stopifnot(n_distinct(raw_df$dummy_2020_to_2022) > 1)

  df <- raw_df %>%
    group_by(State) %>%
    mutate(
      abortion_b  = mean(abortion_access),
      fp_b        = mean(family_planning_contraceptive_access),
      insurance_b = mean(health_insurance_coverage_affordability),
      mcc_b       = mean(maternal_child_care_support),
      econ_b      = mean(family_economic_security),
      struct_b    = mean(structural)
    ) %>%
    ungroup()

  list(label = label, fit = sem(model, data = df, cluster = "State", estimator = "MLR"))
}


runs <- list(
  run_sem("2014-2024 main",           2014, 2024, model_main),
  run_sem("2018-2024 main",           2018, 2024, model_main),
  run_sem("2014-2024 lag1",           2014, 2024, model_main, data = lag_all),
  run_sem("2014-2024 drop_abortion",  2014, 2024, model_drop_abortion),
  run_sem("2014-2024 drop_fp",        2014, 2024, model_drop_fp),
  run_sem("2014-2024 drop_insurance", 2014, 2024, model_drop_insurance),
  run_sem("2014-2024 drop_mcc",       2014, 2024, model_drop_mcc),
  run_sem("2014-2024 drop_econ",      2014, 2024, model_drop_econ)
)


for (r in runs) {
  cat("==================================", r$label, "==================================\n")
  print(summary(r$fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE))
  print(standardizedSolution(r$fit, type = "std.all", level = 0.95), nd = 4)
  cat("\n\n")
}
