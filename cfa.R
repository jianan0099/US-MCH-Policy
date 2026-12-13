library(readr)
library(dplyr)
library(lavaan)
library(semTools)
proj_dir <- "~/mch_policies"
data_file <- "data_df.csv"

inds <- c("abortion_access", "family_planning_contraceptive_access",
          "health_insurance_coverage_affordability",
          "maternal_child_care_support", "family_economic_security")

raw_df <- read_csv(file.path(proj_dir, data_file), show_col_types = FALSE) %>%
  transmute(State = factor(State), Year = as.integer(Year), across(all_of(inds)))

stopifnot(
  n_distinct(raw_df$State) == 51,
  n_distinct(raw_df$Year)  == 11,
  nrow(distinct(raw_df, State, Year)) == nrow(raw_df),
  nrow(raw_df) == 51 * 11,
  !anyNA(raw_df[inds])
)


m_single <- '
  PolicyEnv =~ 1*abortion_access +
               family_planning_contraceptive_access +
               health_insurance_coverage_affordability +
               maternal_child_care_support +
               family_economic_security
'
fits <- list("Pooled CFA" =
               cfa(m_single, data = raw_df, cluster = "State", estimator = "MLR"))


for (yy in sort(unique(raw_df$Year))) {
  fits[[sprintf("Year-specific CFA, %d", yy)]] <- cfa(m_single, data = filter(raw_df, Year == yy), estimator = "MLR")
}


for (label in names(fits)) {
  cat("==================================", label, "==================================\n")
  print(summary(fits[[label]], fit.measures = TRUE, standardized = TRUE, rsquare = TRUE))
  print(standardizedSolution(fits[[label]], type = "std.all", level = 0.95), nd = 4)
  cat("\n\n")
}

cat("Omega, pooled:", sprintf("%.4f", semTools::compRelSEM(fits[[1]])), "\n")

write_csv(cbind(raw_df[, c("State", "Year")], lavPredict(fits[[1]])), file.path(proj_dir, "policy_env.csv"))
