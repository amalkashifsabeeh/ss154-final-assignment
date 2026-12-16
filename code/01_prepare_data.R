# =====================================================================
# 01_prepare_data.R
# In this script I load our state-year data, make the outcome and the
# variables I need for difference-in-differences, and print the numbers
# for Tables 1 and 2 in the paper.
# I run this one first because it saves data/panel_clean.rds, which the
# other two scripts use.
# =====================================================================

# ---- 0. Packages ----
# I install any packages that are missing and then load them.
packages <- c("dplyr", "readr", "tidyr", "knitr")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(dplyr)
library(readr)
library(tidyr)
library(knitr)

dir.create("output", showWarnings = FALSE)   # I save all tables and figures here

# ---- 1. Import ----
# I read in the data. Each row is one state in one year.
raw_data <- read_csv("data/marijuana_traffic_panel.csv", show_col_types = FALSE)
print(names(raw_data))

# Some numbers have commas in them (like "46,968"), so I use parse_number
# to turn them into real numbers.
num <- function(x) parse_number(as.character(x))

# ---- 2. Clean and build variables ----
data <- raw_data %>%
  transmute(
    state        = State,
    year         = as.integer(Year),
    legal        = as.integer(`Recreational Marijuana Legalization (1 = in effect by July 1)`),
    fatalities   = num(`Traffic Fatalities`),
    vmt_millions = num(`Vehicle Miles Traveled (millions)`),
    political    = trimws(`State Political Environment (Dem / Rep / Divided)`),
    baseline_use = num(`Baseline Marijuana Use Prevalence, age 12+ (%, 2010-2011)`),
    unemployment = num(`State Unemployment Rate (%)`)
  ) %>%
  # I calculate the fatality rate myself from deaths and miles driven,
  # because the rate column in the sheet is rounded to 2 decimals.
  mutate(fatality_rate = fatalities / vmt_millions * 1000) %>%
  group_by(state) %>%
  mutate(
    # first_treated is the first year a state counts as legalized.
    # I set it to 0 for states that never legalized, because that's what
    # the did package expects.
    first_treated = if (any(legal == 1)) min(year[legal == 1]) else 0L,
    ever_treated  = as.integer(first_treated > 0),
    # event_time counts the years before (negative) or after legalization.
    event_time    = if_else(ever_treated == 1, year - first_treated, NA_integer_)
  ) %>%
  ungroup() %>%
  mutate(
    state_id   = as.integer(factor(state)),        # did needs a number for each state
    republican = as.integer(political == "Rep"),   # Democratic control is the baseline
    divided    = as.integer(political == "Divided")
  )

# ---- 3. Checks ----
# I check that we have all 50 states for all 15 years and nothing is missing.
stopifnot(nrow(data) == 750, n_distinct(data$state) == 50)
stopifnot(all(table(data$state) == 15))
stopifnot(sum(is.na(select(data, -event_time))) == 0)
# I check that no state goes back from legal (1) to not legal (0).
stopifnot(all(data %>% group_by(state) %>% arrange(year) %>%
                summarise(ok = all(diff(legal) >= 0)) %>% pull(ok)))
cat("Observations:", nrow(data), "| States:", n_distinct(data$state),
    "| Treated state-years:", sum(data$legal), "\n")

# I count how many states legalized in each year (0 = never legalized).
data %>% distinct(state, first_treated) %>%
  count(first_treated, name = "number_of_states") %>% print()

# ---- 4. Table 1: summary statistics for all variables ----
# For each variable I get the mean, median, SD, min and max.
summ <- function(x) c(Mean = mean(x), Median = median(x), SD = sd(x), Min = min(x), Max = max(x))
table1 <- rbind(
  `Traffic fatality rate (per billion VMT)` = summ(data$fatality_rate),
  `Traffic fatalities`                      = summ(data$fatalities),
  `VMT (billions)`                          = summ(data$vmt_millions / 1000),
  `Recreational marijuana legal (0/1)`      = summ(data$legal),
  `Baseline marijuana use, 12+ (%)`         = summ(data$baseline_use),
  `Unemployment rate (%)`                   = summ(data$unemployment)
)
print(round(table1, 2))
# I save the table as HTML so I can copy it into the paper as a real table, not a screenshot.
writeLines(kable(round(table1, 2), format = "html",
                 caption = "Table 1. Summary statistics, 50 U.S. states, 2010 to 2024 (N = 750 state-years)"),
           "output/table1_summary_stats.html")
# I also get the share of state-years under each type of party control.
print(round(prop.table(table(data$political)), 3))

# ---- 5. Table 2: pre-legalization comparison (2010 to 2012) ----
# I compare states that later legalized with states that never did, using
# only 2010 to 2012, to show how different they were before any law passed.
table2 <- data %>%
  filter(year <= 2012) %>%
  group_by(ever_treated) %>%
  summarise(fatality_rate = mean(fatality_rate),
            baseline_use  = mean(baseline_use),
            unemployment  = mean(unemployment),
            vmt_billions  = mean(vmt_millions) / 1000,
            pct_dem       = 100 * mean(political == "Dem"),
            pct_rep       = 100 * mean(political == "Rep"))
print(table2)
writeLines(kable(table2, format = "html", digits = 2,
                 caption = "Table 2. Characteristics before legalization (2010 to 2012)"),
           "output/table2_pre_legalization.html")

# ---- 6. Save ----
# I save the cleaned data so the other scripts can use it.
saveRDS(data, "data/panel_clean.rds")
