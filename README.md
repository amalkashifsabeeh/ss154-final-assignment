# Recreational Marijuana Legalization and Traffic Fatalities in U.S. States, 2010 to 2024

This is our SS154 final project at Minerva University. We look at whether legalizing recreational
marijuana changed traffic deaths per billion vehicle miles traveled (VMT) in the 50 U.S. states from
2010 to 2024. Our main method is staggered difference-in-differences (Callaway and Sant'Anna, 2021).

## Repository structure

| Folder / file | What it contains |
|---|---|
| `data/marijuana_traffic_panel.csv` | Our dataset: one row per state per year, 50 states x 15 years = 750 rows, 19 columns, nothing missing |
| `data/codebook.md` | What each variable means, its unit and where it comes from |
| `code/00_run_all.R` | Runs the three scripts below in order |
| `code/01_prepare_data.R` | Loads the data, makes the outcome and the DiD variables (cohort, event time), and prints the summary statistics |
| `code/02_did_analysis.R` | Our main analysis: naive regression, 2x2 DiD, two-way fixed effects, Callaway and Sant'Anna, event study, effects by cohort, robustness checks and practical significance |
| `code/03_ols_weighting.R` | Our earlier analysis, kept for comparison: OLS with year fixed effects and entropy balancing |
| `code/04_placebo_robustness.R` | Placebo tests (fake legalization dates, randomization inference) and extra robustness checks (pre-COVID sample, dropping 2024, dropping Colorado and Washington, balanced window, log outcome, leave one cohort out) |
| `output/` | Created when you run the code: figures (PNG) and tables (HTML and CSV) for the paper |

## How to run

1. Open R or RStudio and set this folder as the working directory.
2. Run `code/00_run_all.R` to run everything in order, or run the scripts one by one:
   `01_prepare_data.R` first (it saves the cleaned data the others use), then
   `02_did_analysis.R` for the main results, `03_ols_weighting.R` for the comparison, and
   `04_placebo_robustness.R` for the placebo tests and robustness checks (it needs the main
   results table from `02_did_analysis.R`, and takes about a minute).

The scripts install any packages you're missing. The main ones are `did`, `fixest`, `dplyr`, `readr`,
`tidyr`, `ggplot2`, `WeightIt` and `cobalt`. The standard errors and the placebo tests use a bootstrap
and random reshuffles, so each script sets a random seed. Running the code again gives the same numbers.

## What each output is used for in the paper

| File in `output/` | Paper |
|---|---|
| `table1_summary_stats.html` | Table 1, summary statistics |
| `table2_pre_legalization.html` | Table 2, states before legalization |
| `fig_raw_trends.png` | Raw trends figure |
| `table_main_results.csv` | Main results table |
| `fig_event_study_anticipation.png` | Event study allowing one year of anticipation (Figure 3) |
| `fig_event_study.png` | Full event study (Appendix D) |
| `fig_cohort_effects.png` | Effects by adoption cohort (Figure 4) |
| `fig_love_plot.png` | Comparison with entropy balancing |
| `table_placebo_robustness.csv` | Placebo and robustness table |
| `fig_placebo_robustness.png` | Placebo tests and robustness checks figure |
| `fig_randomization_inference.png` | Randomization inference figure |
| `table_leave_one_cohort_out.csv` | Leave one cohort out estimates |

## Data sources

- Traffic fatalities and VMT, 2010 to 2023: NHTSA, *Traffic Safety Facts: State Traffic Data* (FARS, FHWA)
- Traffic fatalities and VMT, 2024: IIHS (2026), *Fatality Facts 2024: State by State*
- Legalization effective dates: Wikipedia, *Legality of cannabis by U.S. jurisdiction*
- Party control: NCSL, *State and Legislative Partisan Composition* (yearly tables)
- Baseline marijuana use: SAMHSA, 2010 to 2011 NSDUH state estimates, Table 3
- Unemployment: U.S. Bureau of Labor Statistics, *Regional and State Unemployment* annual averages

The same data is also in this Google Sheet:
https://docs.google.com/spreadsheets/d/1bBATqFHkUk8XbRB7GmyldQooGFkDQjOm6V8Li7pVHcc/edit?usp=sharing

## Authors

[Names in alphabetical order]
