# Maternal and infant mortality across US states in relation to reproductive health, insurance coverage and family support policies

## Files

- `data_df.csv`: state-year panel (50 states and DC, 2014–2024) of policy indices and mortality outcomes.
- `cfa.R`: confirmatory factor analysis (pooled and year-specific); writes factor scores to `policy_env.csv`.
- `sem.R`: multilevel structural equation models relating the policy environment to maternal, pregnancy-related, and infant mortality, with all sensitivity analyses.

## Setup

Set `proj_dir` at the top of each script to the folder containing `data_df.csv`.

## Note

CDC WONDER suppresses counts between 1 and 9 deaths. Recovered counts below 10 were used in estimation but are not reported due to confidentiality constraints.
These cells are blank in `data_df.csv`, so `sem.R` requires the unsuppressed data to reproduce the results.
