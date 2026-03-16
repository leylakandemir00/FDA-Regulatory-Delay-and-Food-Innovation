# ==============================================================================
# 04_analysis.R
# First stage, OLS, reduced form, and 2SLS estimation
# Author: Leyla Kandemir
# Last updated: March 2026
# ==============================================================================

library(tidyverse)
library(fixest)       # For fixed effects and IV estimation
library(ivreg)        # For 2SLS
library(modelsummary) # For regression tables
library(survival)     # For Kaplan-Meier curves

# ------------------------------------------------------------------------------
# 1. Load analysis-ready data
# ------------------------------------------------------------------------------
df <- read_csv("data/gras_merged.csv")

cat("Analysis sample:", nrow(df), "notifications with firm-level outcomes\n")

# ------------------------------------------------------------------------------
# 2. Covariate balance test
# ------------------------------------------------------------------------------
# Test whether observable firm characteristics are balanced across
# above-median vs below-median queue submissions (quasi-random assignment check)

df <- df %>%
  mutate(high_queue = queue_length > median(queue_length, na.rm = TRUE))

balance_vars <- c("pre_funding_millions", "firm_age_at_filing", "is_resubmission")

cat("\n--- Covariate Balance Test ---\n")
for (var in balance_vars) {
  if (var %in% names(df)) {
    t_result <- t.test(df[[var]] ~ df$high_queue)
    cat(sprintf("%-25s | High queue mean: %6.2f | Low queue mean: %6.2f | p-value: %.3f\n",
                var, t_result$estimate[2], t_result$estimate[1], t_result$p.value))
  }
}

# ------------------------------------------------------------------------------
# 3. First stage: Queue length -> Review duration
# ------------------------------------------------------------------------------
# The instrument must be relevant: more pending notifications at filing date
# should predict longer review duration

first_stage <- feols(
  review_days ~ queue_length + i(file_year) | 0,
  data = df
)

cat("\n--- First Stage ---\n")
cat("Coefficient on queue_length:", 
    round(coef(first_stage)["queue_length"], 3), "\n")
cat("First-stage F-statistic:", 
    round(fitstat(first_stage, "ivf")$ivf$stat, 1), "\n")

# With controls
first_stage_controls <- feols(
  review_days ~ queue_length + is_resubmission + i(file_year) + i(substance_type) | 0,
  data = df
)

# ------------------------------------------------------------------------------
# 4. OLS: Review duration -> Firm outcomes (biased)
# ------------------------------------------------------------------------------
# Biased because review duration reflects unobserved submission quality

ols_survival <- feols(
  firm_alive_36m ~ review_days + i(file_year) | 0,
  data = df
)

ols_funding <- feols(
  raised_funding_24m ~ review_days + i(file_year) | 0,
  data = df
)

cat("\n--- OLS Results (biased) ---\n")
cat("Review duration on 36-month survival:", 
    round(coef(ols_survival)["review_days"], 5), "\n")
cat("Review duration on funding within 24m:", 
    round(coef(ols_funding)["review_days"], 5), "\n")

# ------------------------------------------------------------------------------
# 5. Reduced form: Queue length -> Firm outcomes
# ------------------------------------------------------------------------------
rf_survival <- feols(
  firm_alive_36m ~ queue_length + i(file_year) | 0,
  data = df
)

rf_funding <- feols(
  raised_funding_24m ~ queue_length + i(file_year) | 0,
  data = df
)

cat("\n--- Reduced Form ---\n")
cat("Queue length on 36-month survival:", 
    round(coef(rf_survival)["queue_length"], 5), "\n")
cat("Queue length on funding within 24m:", 
    round(coef(rf_funding)["queue_length"], 5), "\n")

# ------------------------------------------------------------------------------
# 6. 2SLS: Instrumented review duration -> Firm outcomes
# ------------------------------------------------------------------------------
iv_survival <- feols(
  firm_alive_36m ~ i(file_year) | 0 | review_days ~ queue_length,
  data = df
)

iv_funding <- feols(
  raised_funding_24m ~ i(file_year) | 0 | review_days ~ queue_length,
  data = df
)

cat("\n--- 2SLS Results ---\n")
cat("IV estimate on 36-month survival:", 
    round(coef(iv_survival)["fit_review_days"], 5), "\n")
cat("IV estimate on funding within 24m:", 
    round(coef(iv_funding)["fit_review_days"], 5), "\n")

# ------------------------------------------------------------------------------
# 7. Results table
# ------------------------------------------------------------------------------
models <- list(
  "First Stage" = first_stage,
  "OLS: Survival" = ols_survival,
  "RF: Survival" = rf_survival,
  "2SLS: Survival" = iv_survival,
  "OLS: Funding" = ols_funding,
  "RF: Funding" = rf_funding,
  "2SLS: Funding" = iv_funding
)

msummary(models,
         output = "output/main_results.tex",
         stars = c('*' = 0.1, '**' = 0.05, '***' = 0.01),
         title = "Effect of FDA Review Duration on Startup Outcomes")

cat("\nResults table saved to output/main_results.tex\n")

# ------------------------------------------------------------------------------
# 8. Descriptive: Kaplan-Meier survival curves by review duration
# ------------------------------------------------------------------------------
df_surv <- df %>%
  filter(!is.na(review_days) & !is.na(months_to_exit)) %>%
  mutate(
    long_review = ifelse(review_days > median(review_days, na.rm = TRUE),
                         "Above median review", "Below median review")
  )

km_fit <- survfit(Surv(months_to_exit, firm_exited) ~ long_review, data = df_surv)

png("output/km_survival_curves.png", width = 800, height = 500)
plot(km_fit, 
     col = c("steelblue", "coral"),
     lwd = 2,
     xlab = "Months after GRAS filing",
     ylab = "Survival probability",
     main = "Firm Survival by FDA Review Duration (Descriptive)")
legend("bottomleft", 
       legend = c("Below median review time", "Above median review time"),
       col = c("steelblue", "coral"), lwd = 2)
dev.off()

cat("Kaplan-Meier curves saved to output/km_survival_curves.png\n")
cat("\n=== Analysis complete ===\n")
