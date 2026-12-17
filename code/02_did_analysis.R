# =====================================================================
# 02_did_analysis.R
# This is our main analysis. I estimate how recreational marijuana
# legalization affected traffic deaths per billion VMT using staggered
# difference-in-differences (Callaway and Sant'Anna, 2021), and I compare it
# with simpler methods. I run 01_prepare_data.R before this.
# =====================================================================

# ---- 0. Packages ----
packages <- c("did", "dplyr", "tidyr", "ggplot2", "fixest")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(did)
library(dplyr)
library(tidyr)
library(ggplot2)
library(fixest)

set.seed(42)   # the did standard errors use a bootstrap, so I set a seed to get the same results each time
dir.create("output", showWarnings = FALSE)
data <- readRDS("data/panel_clean.rds")

# =====================================================
# 1. Raw trends: ever-legalized vs never-legalized states
# =====================================================
# I plot the average fatality rate each year for states that legalized and
# states that never did. This is a first look at whether the two groups moved
# together before the first laws took effect in 2013.
trends <- data %>%
  mutate(group = if_else(ever_treated == 1, "Ever legalized (24 states)",
                         "Never legalized (26 states)")) %>%
  group_by(year, group) %>%
  summarise(mean_rate = mean(fatality_rate), .groups = "drop")

# I mark 2012.5 with a dashed line, right before the first laws took effect.
p_trends <- ggplot(trends, aes(x = year, y = mean_rate, color = group)) +
  geom_vline(xintercept = 2012.5, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 2010:2024) +
  labs(title = "Traffic fatality rate by legalization status, 2010 to 2024",
       x = "Year", y = "Deaths per billion VMT", color = NULL,
       caption = "Dashed line: first legalization takes effect (Colorado and Washington, 2013).") +
  theme_minimal() + theme(legend.position = "bottom")
print(p_trends)
ggsave("output/fig_raw_trends.png", p_trends, width = 8, height = 5, dpi = 300)

# =====================================================
# 2. Benchmarks: naive regression, simple 2x2, two-way fixed effects
# =====================================================
# The naive regression just compares legalized and non-legalized state-years.
# I only use it to show the bias, because it ignores that these states were
# already different before legalization.
naive <- lm(fatality_rate ~ legal, data = data)
print(summary(naive)$coefficients)

# Simple 2x2: I compare Colorado and Washington (first treated in 2013) with
# states that never legalized, before (2010 to 2012) and after (2013 to 2024).
two_by_two <- data %>%
  filter(first_treated %in% c(0, 2013)) %>%
  mutate(group  = if_else(first_treated == 2013, "2013 cohort", "Never treated"),
         period = if_else(year >= 2013, "Post (2013-2024)", "Pre (2010-2012)")) %>%
  group_by(group, period) %>%
  summarise(mean_rate = mean(fatality_rate), .groups = "drop") %>%
  pivot_wider(names_from = period, values_from = mean_rate) %>%
  mutate(change = `Post (2013-2024)` - `Pre (2010-2012)`)
print(two_by_two)
# The DiD is how much the treated states changed minus how much the control states changed.
did_2x2 <- two_by_two$change[two_by_two$group == "2013 cohort"] -
           two_by_two$change[two_by_two$group == "Never treated"]
cat("Simple 2x2 DiD:", round(did_2x2, 3), "\n")

# Two-way fixed effects (state and year fixed effects, SEs clustered by state).
# I include it to compare. Because states legalized at different times, this
# method uses states that already legalized as controls for later ones,
# which can bias the result.
twfe <- feols(fatality_rate ~ legal | state + year, data = data, cluster = ~state)
print(summary(twfe))

# =====================================================
# 3. Main estimate: Callaway and Sant'Anna (2021)
# =====================================================
# This is our main estimate. The model finds the effect for each group of
# states that legalized in the same year, comparing them only with states
# that never legalized or hadn't legalized yet. Then it averages them.
did_model <- att_gt(
  yname = "fatality_rate", tname = "year", idname = "state_id",
  gname = "first_treated", xformla = ~ 1, data = data, panel = TRUE,
  control_group = "notyettreated", anticipation = 0,
  base_period = "universal",      # I compare every year to the year right before legalization
  bstrap = TRUE, biters = 9999, clustervars = "state_id"
)
overall <- aggte(did_model, type = "simple")   # the overall average effect (ATT)
summary(overall)

# =====================================================
# 4. Event study (dynamic effects), including pre-treatment years
# =====================================================
# I look at the effect year by year, including the years before legalization.
# The years before are my parallel trends check: if legalizing states and the
# comparison states were moving together before, these should be close to zero.
dynamic <- aggte(did_model, type = "dynamic")
# I build 95% confidence intervals (estimate plus or minus 1.96 SE) and label
# each year as before or after legalization for the plot.
event_results <- data.frame(event_time = dynamic$egt, att = dynamic$att.egt,
                            se = dynamic$se.egt) %>%
  mutate(lower_ci = att - 1.96 * se, upper_ci = att + 1.96 * se,
         period   = if_else(event_time < 0, "Before legalization", "After legalization"))
print(event_results, digits = 3)

# I plot the years before legalization in grey and the years after in blue.
p_event <- ggplot(event_results, aes(x = event_time, y = att, color = period)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "grey50") +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.2) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = seq(min(event_results$event_time), max(event_results$event_time), 1)) +
  scale_color_manual(values = c("Before legalization" = "grey40",
                                "After legalization" = "steelblue")) +
  labs(title = "Event study: effect of legalization by years since legalization",
       x = "Years since legalization (0 = first treated year)",
       y = "ATT (deaths per billion VMT)", color = NULL,
       caption = "Callaway and Sant'Anna estimates relative to the year before treatment. Bars: pointwise 95% CIs.\nYears 8 to 11 come only from Colorado and Washington.") +
  theme_minimal() + theme(legend.position = "bottom")
print(p_event)
ggsave("output/fig_event_study.png", p_event, width = 9, height = 5, dpi = 300)

# Pre-trend summary: I look at all the coefficients before legalization (leaving out
# event time -1, which is the reference year and is set to 0). If parallel trends
# holds, they should be small and mostly not significant. The did package's own
# joint pre-test can't be computed here (singular covariance matrix), so I
# summarize them myself.
pre <- subset(event_results, event_time <= -2)
cat("Pre-legalization coefficients:", nrow(pre),
    "| mean:", round(mean(pre$att), 3),
    "| significant at 5%:", sum(pre$lower_ci > 0 | pre$upper_ci < 0), "\n")
# I also look at the jump in the year right before legalization (event time -1),
# using the "varying" base period, which compares each year to the one before it.
varying_model <- att_gt(
  yname = "fatality_rate", tname = "year", idname = "state_id",
  gname = "first_treated", xformla = ~ 1, data = data, panel = TRUE,
  control_group = "notyettreated", anticipation = 0,
  base_period = "varying", bstrap = TRUE, biters = 9999, clustervars = "state_id"
)
varying_dyn <- aggte(varying_model, type = "dynamic")
print(data.frame(event_time = varying_dyn$egt, att = round(varying_dyn$att.egt, 3),
                 se = round(varying_dyn$se.egt, 3))[varying_dyn$egt < 0, ])

# Anticipation check. Because of the July 1 rule, 9 states already had the law
# for part of the year before they count as treated (like Colorado in December
# 2012). Here I allow one year of anticipation, so that partly treated year
# isn't used as the comparison year.
antic_model <- att_gt(
  yname = "fatality_rate", tname = "year", idname = "state_id",
  gname = "first_treated", xformla = ~ 1, data = data, panel = TRUE,
  control_group = "notyettreated", anticipation = 1,
  base_period = "universal", bstrap = TRUE, biters = 9999, clustervars = "state_id"
)
antic <- aggte(antic_model, type = "simple")   # overall effect with one year of anticipation
summary(antic)

# Event study for the anticipation model. Now the reference year is event time -2,
# so the partly treated year (-1) is no longer the baseline. I only show 5 years
# before and after, because outside that window only a few cohorts contribute.
antic_dynamic <- aggte(antic_model, type = "dynamic", min_e = -5, max_e = 5)
antic_results <- data.frame(event_time = antic_dynamic$egt, att = antic_dynamic$att.egt,
                            se = antic_dynamic$se.egt) %>%
  mutate(lower_ci = att - 1.96 * se, upper_ci = att + 1.96 * se,
         period = case_when(event_time <= -2 ~ "Before legalization",
                            event_time == -1 ~ "Anticipation year",
                            TRUE ~ "After legalization"))
print(antic_results, digits = 3)

p_event_antic <- ggplot(antic_results, aes(x = event_time, y = att, color = period)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "grey50") +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.2, na.rm = TRUE) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = -5:5) +
  scale_color_manual(values = c("Before legalization" = "grey40",
                                "Anticipation year" = "darkorange",
                                "After legalization" = "steelblue")) +
  labs(title = "Event study allowing one year of anticipation",
       x = "Years since legalization (0 = first treated year)",
       y = "ATT (deaths per billion VMT)", color = NULL,
       caption = "Callaway and Sant'Anna estimates relative to event time -2. Bars: pointwise 95% CIs.\nEvent time -1 is partly treated for 9 states because of the July 1 rule.") +
  theme_minimal() + theme(legend.position = "bottom")
print(p_event_antic)
ggsave("output/fig_event_study_anticipation.png", p_event_antic, width = 9, height = 5, dpi = 300)

# =====================================================
# 5. Effects by adoption cohort
# =====================================================
# I check whether the effect is different for states that legalized in different years.
group_effects <- aggte(did_model, type = "group")
# I also count how many states are in each cohort, since some have only one.
cohort_results <- data.frame(cohort = group_effects$egt, att = group_effects$att.egt,
                             se = group_effects$se.egt) %>%
  mutate(lower_ci = att - 1.96 * se, upper_ci = att + 1.96 * se,
         n_states = sapply(cohort, function(g) n_distinct(data$state[data$first_treated == g])))
print(cohort_results, digits = 3)

# I mark which cohorts have a confidence interval that excludes zero,
# and put the number of states under each year so the reader sees how much data is behind each point.
overall_att <- overall$overall.att   # the main overall estimate from earlier in this script
y_limits <- c(-3, 3.5) # I cut the axis here so the 2015 interval doesn't squash the other cohorts

cohort_results <- cohort_results %>%
  mutate(significant = if_else(lower_ci > 0 | upper_ci < 0, "95% CI excludes zero", "95% CI includes zero"),
         label = factor(paste0(cohort, "\nn = ", n_states)),
         cut_off = lower_ci < y_limits[1] | upper_ci > y_limits[2])

p_cohort <- ggplot(cohort_results, aes(x = label, y = att)) +
  geom_hline(yintercept = 0, color = "grey40") +
  geom_hline(yintercept = overall_att, linetype = "dashed", color = "#D55E00") +
  geom_errorbar(data = filter(cohort_results, !cut_off),
                aes(ymin = lower_ci, ymax = upper_ci, color = significant), width = 0.15, linewidth = 0.6) +
  # Intervals that run past the axis get no end caps, so they don't look like they stop there.
  geom_linerange(data = filter(cohort_results, cut_off),
                 aes(ymin = pmax(lower_ci, y_limits[1]), ymax = pmin(upper_ci, y_limits[2]),
                     color = significant), linewidth = 0.6, show.legend = FALSE) +
  geom_point(aes(color = significant, fill = significant), shape = 21, size = 3, stroke = 1) +
  # I draw arrows at the ends that run past the axis limits.
  geom_segment(data = filter(cohort_results, upper_ci > y_limits[2]),
               aes(xend = label),
               y = y_limits[2] - 0.3, yend = y_limits[2], color = "grey55",
               arrow = arrow(length = unit(0.12, "cm"))) +
  geom_segment(data = filter(cohort_results, lower_ci < y_limits[1]),
               aes(xend = label),
               y = y_limits[1] + 0.3, yend = y_limits[1], color = "grey55",
               arrow = arrow(length = unit(0.12, "cm"))) +
  # For intervals I cut off, I write the full interval next to the bar.
  geom_text(data = filter(cohort_results, cut_off),
            aes(label = sprintf("CI: %.1f to %.1f", lower_ci, upper_ci)),
            y = y_limits[2] - 0.15, hjust = -0.1, size = 3, color = "grey30") +
  # I label the overall line on the far left, under the line, where no points or bars are in the way.
  annotate("text", x = 0.55, y = overall_att - 0.1, label = sprintf("Overall ATT\n= %.2f", overall_att),
           color = "#D55E00", hjust = 0, vjust = 1, size = 3.3, lineheight = 0.9) +
  scale_color_manual(values = c("95% CI excludes zero" = "#0072B2", "95% CI includes zero" = "grey55")) +
  scale_fill_manual(values = c("95% CI excludes zero" = "#0072B2", "95% CI includes zero" = "white")) +
  scale_x_discrete(limits = levels(cohort_results$label)) +  # keep the cohorts in year order
  scale_y_continuous(breaks = -3:3) +
  coord_cartesian(ylim = y_limits) +
  labs(x = "First treated year (n = states in cohort)",
       y = "ATT (deaths per billion VMT)", color = NULL, fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())
print(p_cohort)
ggsave("output/fig_cohort_effects.png", p_cohort, width = 8, height = 5, dpi = 300, bg = "white")

# =====================================================
# 6. Robustness
# =====================================================
# (a) I rerun the model using only states that never legalized as controls.
never_model <- att_gt(
  yname = "fatality_rate", tname = "year", idname = "state_id",
  gname = "first_treated", xformla = ~ 1, data = data, panel = TRUE,
  control_group = "nevertreated", anticipation = 0,
  base_period = "universal", bstrap = TRUE, biters = 9999, clustervars = "state_id"
)
never <- aggte(never_model, type = "simple")
summary(never)

# (b) I compare legalizing states only with control states that had similar
# marijuana use before legalization. Some cohorts have only one state, so the
# model can't be estimated for them; na.rm = TRUE skips those.
adjusted <- tryCatch({
  adjusted_model <- suppressWarnings(att_gt(
    yname = "fatality_rate", tname = "year", idname = "state_id",
    gname = "first_treated", xformla = ~ baseline_use, data = data, panel = TRUE,
    control_group = "notyettreated", est_method = "dr", anticipation = 0,
    base_period = "universal", bstrap = TRUE, biters = 9999, clustervars = "state_id"
  ))
  aggte(adjusted_model, type = "simple", na.rm = TRUE)
}, error = function(e) {
  message("Adjusted model could not be estimated: ", e$message)
  NULL
})
if (!is.null(adjusted)) summary(adjusted)

# =====================================================
# 7. Summary table of all estimates
# =====================================================
# I put all the estimates in one table and save it for the paper.
results <- data.frame(
  Model = c("Naive regression (descriptive)", "Simple 2x2 (2013 cohort)",
            "Two-way fixed effects", "Staggered DiD (main)",
            "Staggered DiD: one year of anticipation",
            "Staggered DiD: never-treated controls"),
  Estimate = c(unname(coef(naive)["legal"]), did_2x2, unname(coef(twfe)["legal"]),
               overall$overall.att, antic$overall.att, never$overall.att),
  SE = c(NA_real_, NA_real_, unname(se(twfe)["legal"]),
         overall$overall.se, antic$overall.se, never$overall.se)
)
if (!is.null(adjusted)) {
  results <- bind_rows(results, data.frame(Model = "Staggered DiD: baseline use covariate",
                                           Estimate = adjusted$overall.att,
                                           SE = adjusted$overall.se))
}
# I add 95% confidence intervals and p-values to every estimate.
results <- results %>%
  mutate(Lower_CI = Estimate - 1.96 * SE, Upper_CI = Estimate + 1.96 * SE,
         P_value  = 2 * pnorm(-abs(Estimate / SE)))
print(results, digits = 3, row.names = FALSE)
write.csv(results, "output/table_main_results.csv", row.names = FALSE)

# =====================================================
# 8. Practical significance of the main estimate
# =====================================================
# I check how big the effect is in real terms, not just whether it's significant.
att <- overall$overall.att
treated_mean   <- mean(data$fatality_rate[data$legal == 1])             # actual rate after legalization
counterfactual <- treated_mean - att                                      # estimated rate without legalization
pre_mean       <- mean(data$fatality_rate[data$ever_treated == 1 & data$legal == 0])
avg_vmt_bn     <- mean(data$vmt_millions[data$legal == 1]) / 1000         # billions of miles driven per legalized state-year

cat("Observed treated mean:", round(treated_mean, 2), "\n")
cat("Estimated counterfactual mean:", round(counterfactual, 2), "\n")
cat("Effect relative to counterfactual:", round(100 * att / counterfactual, 1), "%\n")
cat("Effect relative to treated states' pre-legalization mean:", round(100 * att / pre_mean, 1), "%\n")
cat("Implied extra deaths per legalized state-year:", round(att * avg_vmt_bn, 1), "\n")
cat("Cohen's d (ATT / SD of fatality rate):", round(att / sd(data$fatality_rate), 2), "\n")

# I record the R and package versions so anyone can reproduce these results.
sessionInfo()
