# ==============================================================================
# 02_construct_queue.R
# Construct the FDA reviewer queue length instrument
# Author: Leyla Kandemir
# Last updated: March 2026
# ==============================================================================

# Load packages
library(tidyverse)
library(lubridate)

# ------------------------------------------------------------------------------
# 1. Load cleaned GRAS data
# ------------------------------------------------------------------------------
gras <- read_csv("data/gras_cleaned.csv")

cat("Loaded", nrow(gras), "GRAS notifications\n")

# ------------------------------------------------------------------------------
# 2. Construct queue length instrument
# ------------------------------------------------------------------------------
# For each notification i filed at date d_i, the queue length is the count of
# OTHER notifications that:
#   (a) were filed BEFORE d_i, AND
#   (b) had NOT yet received an FDA response as of d_i
#
# Formally: Queue_i = |{ j != i : date_filed_j < d_i AND date_response_j > d_i }|
#
# This measures the number of notifications "in the pipeline" competing for
# finite FDA reviewer capacity when firm i submits.

construct_queue <- function(df) {
  # Ensure dates are properly formatted
  df <- df %>%
    mutate(
      date_filed = as.Date(date_filed),
      date_response = as.Date(date_response)
    )
  
  n <- nrow(df)
  queue_length <- numeric(n)
  
  for (i in 1:n) {
    d_i <- df$date_filed[i]
    
    # Count notifications filed before i that are still pending at d_i
    queue_length[i] <- sum(
      df$date_filed < d_i & df$date_response > d_i,
      na.rm = TRUE
    )
    
    # Progress reporting for large datasets
    if (i %% 200 == 0) {
      cat("Processing notification", i, "of", n, "\n")
    }
  }
  
  df$queue_length <- queue_length
  return(df)
}

cat("Constructing queue length for each notification...\n")
gras_with_queue <- construct_queue(gras)

# ------------------------------------------------------------------------------
# 3. Summary statistics for the instrument
# ------------------------------------------------------------------------------
cat("\n--- Queue Length Summary ---\n")
cat("Mean queue length:", round(mean(gras_with_queue$queue_length), 1), "\n")
cat("Median queue length:", round(median(gras_with_queue$queue_length), 1), "\n")
cat("SD queue length:", round(sd(gras_with_queue$queue_length), 1), "\n")
cat("Min:", min(gras_with_queue$queue_length), "\n")
cat("Max:", max(gras_with_queue$queue_length), "\n")

# Queue length over time
queue_by_year <- gras_with_queue %>%
  group_by(file_year) %>%
  summarise(
    mean_queue = mean(queue_length),
    median_queue = median(queue_length),
    n_filings = n(),
    .groups = "drop"
  )

cat("\nQueue length by year:\n")
print(queue_by_year, n = Inf)

# ------------------------------------------------------------------------------
# 4. Visual first stage: queue length vs review duration
# ------------------------------------------------------------------------------
p_first_stage <- ggplot(gras_with_queue, aes(x = queue_length, y = review_days)) +
  geom_point(alpha = 0.3, size = 1.5) +
  geom_smooth(method = "lm", color = "steelblue", se = TRUE) +
  labs(
    title = "Visual First Stage: Queue Length vs. Review Duration",
    subtitle = "Each point is a GRAS notification (2005-2023)",
    x = "Queue Length (pending notifications at time of filing)",
    y = "Review Duration (days)"
  ) +
  theme_minimal(base_size = 12)

ggsave("output/first_stage_scatter.png", p_first_stage, width = 8, height = 6)
cat("\nFirst stage scatter plot saved to output/first_stage_scatter.png\n")

# ------------------------------------------------------------------------------
# 5. Queue length time series
# ------------------------------------------------------------------------------
p_queue_ts <- gras_with_queue %>%
  mutate(file_date_month = floor_date(date_filed, "month")) %>%
  group_by(file_date_month) %>%
  summarise(mean_queue = mean(queue_length), .groups = "drop") %>%
  ggplot(aes(x = file_date_month, y = mean_queue)) +
  geom_line(color = "steelblue") +
  geom_smooth(method = "loess", color = "darkred", se = FALSE, linetype = "dashed") +
  labs(
    title = "FDA GRAS Reviewer Queue Over Time",
    x = "Filing Date",
    y = "Mean Queue Length"
  ) +
  theme_minimal(base_size = 12)

ggsave("output/queue_timeseries.png", p_queue_ts, width = 10, height = 5)
cat("Queue time series saved to output/queue_timeseries.png\n")

# ------------------------------------------------------------------------------
# 6. Save data with queue instrument
# ------------------------------------------------------------------------------
write_csv(gras_with_queue, "data/gras_with_queue.csv")
cat("\nData with queue instrument saved to data/gras_with_queue.csv\n")
