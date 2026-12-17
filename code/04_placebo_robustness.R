# =====================================================================
# 04_placebo_robustness.R
# In this script I run the placebo tests and the extra robustness checks
# for our main Callaway and Sant'Anna estimate (Sections 5.5 to 5.7 in the
# paper). I run 01_prepare_data.R and 02_did_analysis.R before this one,
# because I use the cleaned data and the main results table.
# =====================================================================

# ---- 0. Packages ----
packages <- c("dplyr", "tidyr", "ggplot2")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(dplyr)
library(tidyr)
library(ggplot2)

set.seed(2026)   # the bootstrap and the permutations are random, so I set a seed
dir.create("output", showWarnings = FALSE)
data <- readRDS("data/panel_clean.rds")

# =====================================================
# 1. Helper: Callaway and Sant'Anna "by hand"
# =====================================================
# The placebo tests need the model to be re-estimated thousands of times
# (bootstrap draws and random reshuffles), which is very slow with att_gt().
# Without covariates, the Callaway and Sant'Anna estimate is just a set of
# simple 2x2 comparisons, so I write it out myself:
#   ATT(g, t) = (change in Y for cohort g from year g-1 to year t)
#             - (change in Y for the comparison states over the same years)
# The comparison states are the never-treated states plus the states that
# haven't legalized yet in year t. This is the same as our main model in
# 02_did_analysis.R (not-yet-treated controls, universal base period, no
# anticipation), and in Section 2 below I check that I get the same number.

# I turn the data into a table with one row per state and one column per year.
make_wide <- function(df, y = "fatality_rate") {
  wide <- df %>%
    select(state, year, value = all_of(y)) %>%
    pivot_wider(names_from = year, values_from = value) %>%
    arrange(state)
  cohorts <- df %>% distinct(state, first_treated) %>% arrange(state)
  list(Y = as.matrix(wide[, -1]), years = as.integer(colnames(wide)[-1]),
       g = cohorts$first_treated)
}

# I calculate ATT(g, t) for every cohort g and every year t.
att_gt_by_hand <- function(w, control = "notyettreated") {
  Y <- w$Y; years <- w$years; g <- w$g
  rows <- list()
  for (cohort in sort(setdiff(unique(g), 0))) {
    base <- cohort - 1                          # the year right before legalization
    if (!(base %in% years)) next                # skip cohorts with no year before
    b <- which(years == base)
    treated <- g == cohort
    for (j in seq_along(years)) {
      t <- years[j]
      if (t == base) next
      if (control == "nevertreated") {
        comparison <- g == 0
      } else {
        comparison <- g == 0 | (g > max(t, base) & g != cohort)
      }
      if (sum(comparison) == 0) next
      change <- Y[, j] - Y[, b]
      rows[[length(rows) + 1]] <- c(cohort, t, sum(treated),
                                    mean(change[treated]) - mean(change[comparison]))
    }
  }
  gt <- as.data.frame(do.call(rbind, rows))
  names(gt) <- c("g", "t", "n", "att")
  gt$e <- gt$t - gt$g
  gt
}

# The overall effect (ATT) averages all the years after legalization,
# giving bigger cohorts more weight. This is the same as aggte(type = "simple").
simple_att <- function(gt) {
  post <- filter(gt, t >= g)
  weighted.mean(post$att, post$n)
}

# Everything in one step: wide data in, overall ATT out.
cs_estimate <- function(w, control = "notyettreated", aggregate = simple_att) {
  aggregate(att_gt_by_hand(w, control))
}

# Standard errors: I resample whole states with replacement (so each state
# keeps all of its years together, which is like clustering by state),
# re-estimate, and take the standard deviation of the estimates. A state
# drawn twice simply counts as two states.
cluster_bootstrap <- function(w, estimator, B = 1999) {
  n_states <- nrow(w$Y)
  draws <- replicate(B, {
    pick <- sample(n_states, n_states, replace = TRUE)
    boot_w <- list(Y = w$Y[pick, , drop = FALSE], years = w$years, g = w$g[pick])
    tryCatch(estimator(boot_w), error = function(e) NA_real_)
  })
  sd(draws, na.rm = TRUE)
}

# I keep every result in one table.
results <- data.frame()
add_result <- function(check, type, estimate, se) {
  results <<- bind_rows(results, data.frame(
    Check = check, Type = type, Estimate = estimate, SE = se,
    Lower_CI = estimate - 1.96 * se, Upper_CI = estimate + 1.96 * se,
    P_value = 2 * pnorm(-abs(estimate / se))))
}

# =====================================================
# 2. Check that my helper matches the did package
# =====================================================
main_table <- read.csv("output/table_main_results.csv")
did_main  <- main_table$Estimate[main_table$Model == "Staggered DiD (main)"]
did_never <- main_table$Estimate[main_table$Model == "Staggered DiD: never-treated controls"]
w <- make_wide(data)
my_main   <- cs_estimate(w)
my_never  <- cs_estimate(w, control = "nevertreated")
cat("Main ATT, did package:", round(did_main, 4), "| by hand:", round(my_main, 4), "\n")
cat("Never-treated ATT, did package:", round(did_never, 4), "| by hand:", round(my_never, 4), "\n")
stopifnot(abs(my_main - did_main) < 1e-6, abs(my_never - did_never) < 1e-6)

# =====================================================
# 3. Placebo test 1: fake legalization dates
# =====================================================
# I pretend every legalizing state legalized k years earlier than it really
# did. I only use the "fake" treated years that come before the real law, so
# the true effect is zero. If my design is working, the estimate should be
# close to zero too.
# I leave out the year right before the real law (event time -1), because
# under our July 1 rule 9 of the 24 states already had the law in effect for
# part of that year. Including it would mix a real effect into the placebo.
placebo_estimate <- function(w, k) {
  fake <- w
  fake$g <- ifelse(w$g > 0, w$g - k, 0)
  gt <- att_gt_by_hand(fake)
  # I keep only the fake treated years from the fake date up to two years
  # before the real law (real event time -2). Comparison states in these years
  # are never-treated or not yet (fake) treated, so none of them had legal
  # marijuana either.
  fake_post <- filter(gt, t >= g, t <= g + k - 2)
  weighted.mean(fake_post$att, fake_post$n)
}
for (k in c(2, 3)) {
  est <- placebo_estimate(w, k)
  se  <- cluster_bootstrap(w, function(x) placebo_estimate(x, k))
  add_result(paste("Fake legalization", k, "years early"), "Placebo", est, se)
}

# =====================================================
# 4. Placebo test 2: randomization inference
# =====================================================
# I randomly reshuffle which state gets which legalization year (so the
# number of states in each cohort stays the same) and re-estimate the effect.
# Doing this many times shows how big an "effect" we would find by chance.
# The p-value is the share of fake effects at least as big as the real one.
# This doesn't rely on clustered standard errors, which can be off with only
# 50 states.
n_perm <- 5000
perm <- replicate(n_perm, {
  shuffled <- w
  shuffled$g <- sample(w$g)
  simple_att(att_gt_by_hand(shuffled))
})
p_ri <- mean(abs(perm) >= abs(my_main))
cat("Randomization inference: fake effects have mean", round(mean(perm), 3),
    "and SD", round(sd(perm), 3), "| two-sided p-value:", round(p_ri, 4), "\n")

p_ri_plot <- ggplot(data.frame(att = perm), aes(x = att)) +
  geom_histogram(bins = 60, fill = "grey75", color = "white") +
  geom_vline(xintercept = my_main, color = "#0072B2", linewidth = 1.2) +
  # I put the label in the empty top-left corner so it doesn't cover the bars.
  annotate("text", x = min(perm), y = Inf, vjust = 1.5, hjust = 0, color = "#0072B2",
           label = sprintf("Actual estimate = %.2f (blue line)\nRandomization p = %.3f", my_main, p_ri)) +
  labs(x = "Placebo ATT (deaths per billion VMT)", y = "Number of permutations") +
  theme_minimal() + theme(panel.grid.minor = element_blank())
print(p_ri_plot)
ggsave("output/fig_randomization_inference.png", p_ri_plot, width = 8, height = 4.2, dpi = 300, bg = "white")

# =====================================================
# 5. Robustness checks
# =====================================================
# Each check changes one thing about the main model.
# For the main estimate and the never-treated version I use the did package
# standard errors from 02_did_analysis.R, so the paper reports one standard
# error for each of them. The other checks use my state bootstrap, because
# the did package can't run them directly.
did_se <- function(model) main_table$SE[main_table$Model == model]

# (a) Main model, for reference
add_result("Main estimate (not-yet-treated controls)", "Main",
           my_main, did_se("Staggered DiD (main)"))

# (b) Only never-treated states as controls
add_result("Never-treated controls", "Robustness", my_never,
           did_se("Staggered DiD: never-treated controls"))

# (c) Pre-COVID years only (2010 to 2019), so the pandemic rise in deaths isn't included
pre_covid <- make_wide(filter(data, year <= 2019))
add_result("Pre-COVID sample, 2010 to 2019", "Robustness",
           cs_estimate(pre_covid), cluster_bootstrap(pre_covid, cs_estimate))

# (d) Drop 2024, the only year that comes from IIHS instead of NHTSA
no_2024 <- make_wide(filter(data, year <= 2023))
add_result("Drop 2024 (different data source)", "Robustness",
           cs_estimate(no_2024), cluster_bootstrap(no_2024, cs_estimate))

# (e) Drop Colorado and Washington, the only states we see 8+ years after legalization
no_2013 <- make_wide(filter(data, first_treated != 2013))
add_result("Drop Colorado and Washington", "Robustness",
           cs_estimate(no_2013), cluster_bootstrap(no_2013, cs_estimate))

# (f) Balanced window: the first four years after legalization (event times 0 to 3),
# only for cohorts we observe for all four years (2013 to 2021). This way every
# year in the average comes from the same states.
balanced_att <- function(gt, max_e = 3) {
  gt %>%
    filter(g + max_e <= 2024, e >= 0, e <= max_e) %>%
    group_by(e) %>%
    summarise(att = weighted.mean(att, n), .groups = "drop") %>%
    pull(att) %>% mean()
}
add_result("Balanced window, years 0 to 3", "Robustness",
           cs_estimate(w, aggregate = balanced_att),
           cluster_bootstrap(w, function(x) cs_estimate(x, aggregate = balanced_att)))

# (g) Log of the fatality rate, so the effect reads as a percent change
data <- data %>% mutate(log_rate = log(fatality_rate))
w_log <- make_wide(data, y = "log_rate")
log_est <- cs_estimate(w_log)
add_result("Log fatality rate", "Robustness (log scale)", log_est,
           cluster_bootstrap(w_log, cs_estimate))
cat("Log model: legalization changes the fatality rate by about",
    round(100 * (exp(log_est) - 1), 1), "%\n")

# (h) Leave one cohort out: I drop each cohort in turn to see if one drives the result
leave_one_out <- data.frame(dropped_cohort = sort(setdiff(unique(data$first_treated), 0))) %>%
  rowwise() %>%
  mutate(att = cs_estimate(make_wide(filter(data, first_treated != dropped_cohort)))) %>%
  ungroup()
print(leave_one_out, digits = 3)

# I also bring in the estimates from 02_did_analysis.R that use the did
# package directly (anticipation and the baseline use covariate).
from_02 <- main_table %>%
  filter(Model %in% c("Staggered DiD: one year of anticipation",
                      "Staggered DiD: baseline use covariate")) %>%
  transmute(Check = c("Staggered DiD: one year of anticipation" = "One year of anticipation*",
                      "Staggered DiD: baseline use covariate" = "Baseline marijuana use covariate (DR)*")[Model],
            Type = "Robustness", Estimate, SE, Lower_CI, Upper_CI, P_value)
results <- bind_rows(results, from_02)

print(results, digits = 3, row.names = FALSE)
write.csv(results, "output/table_placebo_robustness.csv", row.names = FALSE)
write.csv(leave_one_out, "output/table_leave_one_cohort_out.csv", row.names = FALSE)

# =====================================================
# 6. Figure: all placebo and robustness estimates
# =====================================================
# I leave out the log model, because it's on a different scale.
plot_order <- c("Fake legalization 2 years early", "Fake legalization 3 years early",
                "Main estimate (not-yet-treated controls)", "Never-treated controls",
                "One year of anticipation*", "Baseline marijuana use covariate (DR)*",
                "Pre-COVID sample, 2010 to 2019", "Drop 2024 (different data source)",
                "Drop Colorado and Washington", "Balanced window, years 0 to 3")
plot_data <- results %>%
  filter(Check %in% plot_order) %>%
  mutate(Check = factor(Check, levels = rev(plot_order)),
         Group = case_when(Type == "Placebo" ~ "Placebo test",
                           Type == "Main" ~ "Main estimate",
                           TRUE ~ "Robustness check"))

p_robust <- ggplot(plot_data, aes(x = Estimate, y = Check, color = Group)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = Lower_CI, xmax = Upper_CI), width = 0.2, orientation = "y") +
  geom_point(size = 2.5) +
  # Same colour-blind safe colours as our other figures.
  scale_color_manual(values = c("Placebo test" = "#D55E00", "Main estimate" = "#0072B2",
                                "Robustness check" = "grey40")) +
  labs(x = "Estimated effect (deaths per billion VMT)", y = NULL, color = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
print(p_robust)
ggsave("output/fig_placebo_robustness.png", p_robust, width = 9, height = 5.5, dpi = 300, bg = "white")

# =====================================================
# 7. Numbers for the conclusion (practical significance)
# =====================================================
treated_mean   <- mean(data$fatality_rate[data$legal == 1])
counterfactual <- treated_mean - my_main
vmt_2024_bn    <- sum(data$vmt_millions[data$year == 2024 & data$legal == 1]) / 1000
cat("Effect relative to counterfactual:", round(100 * my_main / counterfactual, 1), "%\n")
cat("Implied extra deaths across the legal states in 2024:", round(my_main * vmt_2024_bn), "\n")
