# ==============================================================================
# 01_download_clean_gras.R
# Download and clean the FDA GRAS Notification Inventory
# Author: Leyla Kandemir
# Last updated: March 2026
# ==============================================================================

# Load packages
library(tidyverse)
library(readxl)
library(lubridate)
library(janitor)

# ------------------------------------------------------------------------------
# 1. Load raw data
# ------------------------------------------------------------------------------
# The FDA GRAS Notification Inventory can be downloaded in Excel format from:
# https://www.cfsanappsexternal.fda.gov/scripts/fdcc/?set=GRASNotices
# Save the downloaded file as data/raw_gras_inventory.xlsx

raw_gras <- read_excel("data/raw_gras_inventory.xlsx") %>%
  clean_names()

cat("Raw GRAS inventory loaded:", nrow(raw_gras), "notifications\n")

# ------------------------------------------------------------------------------
# 2. Parse and standardize dates
# ------------------------------------------------------------------------------
gras_clean <- raw_gras %>%
  mutate(
    # Parse date fields — format may vary across entries
    date_filed = parse_date_time(date_of_filing, orders = c("mdy", "ymd", "dmy")),
    date_response = parse_date_time(fda_response_date, orders = c("mdy", "ymd", "dmy")),
    
    # Calculate review duration in days
    review_days = as.numeric(difftime(date_response, date_filed, units = "days")),
    
    # Extract year and quarter of filing
    file_year = year(date_filed),
    file_quarter = quarter(date_filed),
    file_yearqtr = paste0(file_year, "Q", file_quarter)
  )

# ------------------------------------------------------------------------------
# 3. Standardize FDA response categories
# ------------------------------------------------------------------------------
gras_clean <- gras_clean %>%
  mutate(
    fda_outcome = case_when(
      str_detect(tolower(fda_response), "no questions")    ~ "no_questions",
      str_detect(tolower(fda_response), "insufficient")    ~ "insufficient_basis",
      str_detect(tolower(fda_response), "ceased")          ~ "ceased",
      str_detect(tolower(fda_response), "pending")         ~ "pending",
      TRUE                                                  ~ "other"
    )
  )

cat("\nFDA outcome distribution:\n")
print(table(gras_clean$fda_outcome))

# ------------------------------------------------------------------------------
# 4. Standardize notifier (company) names
# ------------------------------------------------------------------------------
# Company names are recorded inconsistently — abbreviations, legal suffixes,
# subsidiary vs. parent names. This step standardizes the most common variations.

gras_clean <- gras_clean %>%
  mutate(
    notifier_clean = notifier %>%
      str_to_lower() %>%
      str_trim() %>%
      # Remove common legal suffixes
      str_remove_all("\\b(inc\\.?|llc\\.?|ltd\\.?|corp\\.?|co\\.?|l\\.?p\\.?)\\b") %>%
      # Remove punctuation except hyphens
      str_remove_all("[^a-z0-9\\s-]") %>%
      # Collapse multiple spaces
      str_squish()
  )

cat("\nUnique notifiers (raw):", n_distinct(gras_clean$notifier), "\n")
cat("Unique notifiers (cleaned):", n_distinct(gras_clean$notifier_clean), "\n")

# ------------------------------------------------------------------------------
# 5. Flag resubmissions
# ------------------------------------------------------------------------------
# The FDA inventory notes when a notification is a resubmission of a previously
# ceased notice. We flag these because they represent a different type of filing.

gras_clean <- gras_clean %>%
  mutate(
    is_resubmission = str_detect(tolower(notifier), "resubmi") |
                      str_detect(tolower(substance), "resubmi") |
                      !is.na(related_grn)
  )

cat("\nResubmissions:", sum(gras_clean$is_resubmission, na.rm = TRUE), "\n")

# ------------------------------------------------------------------------------
# 6. Filter sample
# ------------------------------------------------------------------------------
# Restrict to notifications filed 2005-2023 (to allow 24+ months of post-filing
# outcome observation). Exclude notifications ceased within 90 days (likely
# voluntary withdrawal rather than FDA delay).

gras_sample <- gras_clean %>%
  filter(
    file_year >= 2005,
    file_year <= 2023,
    # Exclude very quick voluntary withdrawals
    !(fda_outcome == "ceased" & review_days < 90)
  )

cat("\nFinal sample:", nrow(gras_sample), "notifications\n")
cat("Date range:", as.character(min(gras_sample$date_filed, na.rm = TRUE)),
    "to", as.character(max(gras_sample$date_filed, na.rm = TRUE)), "\n")

# ------------------------------------------------------------------------------
# 7. Summary statistics
# ------------------------------------------------------------------------------
cat("\n--- Summary Statistics ---\n")
cat("Mean review duration (days):", 
    round(mean(gras_sample$review_days, na.rm = TRUE), 1), "\n")
cat("Median review duration (days):", 
    round(median(gras_sample$review_days, na.rm = TRUE), 1), "\n")
cat("SD review duration (days):", 
    round(sd(gras_sample$review_days, na.rm = TRUE), 1), "\n")

# Outcome distribution in sample
cat("\nOutcome distribution in sample:\n")
gras_sample %>%
  count(fda_outcome) %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  print()

# ------------------------------------------------------------------------------
# 8. Save cleaned data
# ------------------------------------------------------------------------------
write_csv(gras_sample, "data/gras_cleaned.csv")
cat("\nCleaned data saved to data/gras_cleaned.csv\n")
