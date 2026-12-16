# =====================================================================
# 03_ols_weighting.R
# This is our earlier analysis from Assignment 3, which I keep to compare with
# the DiD results: OLS with year fixed effects and entropy balancing. Both only
# work if there are no confounders we didn't measure, which DiD doesn't need.
# I run 01_prepare_data.R before this.
# =====================================================================

# ---- 0. Packages ----
packages <- c("car", "WeightIt", "cobalt", "lmtest", "sandwich", "ggplot2")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(car); library(WeightIt); library(cobalt)
library(lmtest); library(sandwich); library(ggplot2)

dir.create("output", showWarnings = FALSE)
data <- readRDS("data/panel_clean.rds")
# Democratic control is the baseline, and I turn year into dummies (year fixed effects).
data$political <- factor(data$political, levels = c("Dem", "Divided", "Rep"))
data$year_f    <- factor(data$year)

# ---- 1. OLS with the confounders from our DAG ----
ols <- lm(fatality_rate ~ legal + political + baseline_use + unemployment + year_f, data = data)
print(summary(ols)$coefficients[1:6, ])
print(confint(ols)["legal", ])
# I also cluster standard errors by state, because the same states show up for 15 years.
print(coeftest(ols, vcov = vcovCL, cluster = ~state)["legal", ])

# ---- 2. OLS assumption checks ----
# I check the OLS assumptions: the residual plot for linearity and equal variance,
# and the Q-Q plot for normality.
par(mfrow = c(1, 2))
plot(fitted(ols), resid(ols), xlab = "Predicted fatality rate", ylab = "Residual",
     main = "Residuals vs predicted"); abline(h = 0, lty = 2)
qqnorm(resid(ols)); qqline(resid(ols))
par(mfrow = c(1, 1))
print(vif(ols))       # I check for multicollinearity
print(bptest(ols))    # I test for heteroskedasticity (Breusch-Pagan)

# ---- 3. Entropy balancing (ATT) ----
# I give the untreated state-years weights so their confounders match the treated ones exactly.
W_eb <- weightit(legal ~ political + baseline_use + unemployment + year_f,
                 data = data, method = "ebal", estimand = "ATT")
print(bal.tab(W_eb, un = TRUE, binary = "std", thresholds = c(m = 0.1)))
print(summary(W_eb))   # I check the effective sample size after weighting
fit_eb <- lm_weightit(fatality_rate ~ legal, data = data, weightit = W_eb)
print(summary(fit_eb))
# I rerun it with standard errors clustered by state.
print(summary(lm_weightit(fatality_rate ~ legal, data = data, weightit = W_eb, cluster = ~state)))

# I plot the balance before and after weighting (love plot).
p_love <- love.plot(W_eb, binary = "std", thresholds = c(m = 0.1), abs = TRUE,
                    var.order = "unadjusted",
                    sample.names = c("Before weighting", "After entropy balancing"),
                    title = "Covariate balance before and after entropy balancing")
ggsave("output/fig_love_plot.png", p_love, width = 8, height = 7, dpi = 300)
