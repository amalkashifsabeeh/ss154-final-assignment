# =====================================================================
# 00_run_all.R
# I use this to rerun the whole project from scratch, in the right order.
# Set the working directory to the main project folder before running it.
# =====================================================================

source("code/01_prepare_data.R")   # cleans the data and saves data/panel_clean.rds
source("code/02_did_analysis.R")   # main DiD analysis, figures and results table
source("code/03_ols_weighting.R")  # earlier OLS and entropy balancing, for comparison
source("code/04_placebo_robustness.R")  # placebo tests and extra robustness checks
