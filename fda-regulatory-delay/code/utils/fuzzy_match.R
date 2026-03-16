# ==============================================================================
# utils/fuzzy_match.R
# Custom functions for fuzzy matching firm names across datasets
# Author: Leyla Kandemir
# Last updated: March 2026
# ==============================================================================

library(stringdist)
library(tidyverse)

# ------------------------------------------------------------------------------
# standardize_firm_name()
# Cleans and standardizes a firm name for matching
# ------------------------------------------------------------------------------
standardize_firm_name <- function(name) {
  name %>%
    str_to_lower() %>%
    str_trim() %>%
    # Remove common legal entity suffixes
    str_remove_all("\\b(inc\\.?|incorporated|llc\\.?|ltd\\.?|limited|corp\\.?|corporation|co\\.?|company|l\\.?p\\.?|plc\\.?|gmbh|s\\.?a\\.?|b\\.?v\\.?)\\b") %>%
    # Remove "the" at the beginning
    str_remove("^the\\s+") %>%
    # Remove punctuation except hyphens
    str_remove_all("[^a-z0-9\\s-]") %>%
    # Collapse multiple spaces
    str_squish()
}

# ------------------------------------------------------------------------------
# fuzzy_match_firms()
# Matches firm names from source_df to target_df using string distance
# Returns a dataframe with best matches and similarity scores
# ------------------------------------------------------------------------------
fuzzy_match_firms <- function(source_names, target_names, 
                               method = "jw", max_dist = 0.15) {
  # Standardize both sets of names
  source_clean <- standardize_firm_name(source_names)
  target_clean <- standardize_firm_name(target_names)
  
  # Compute string distance matrix
  dist_matrix <- stringdistmatrix(source_clean, target_clean, method = method)
  
  # For each source name, find the best match in target
  results <- tibble(
    source_name = source_names,
    source_clean = source_clean,
    best_match_idx = apply(dist_matrix, 1, which.min),
    best_match_dist = apply(dist_matrix, 1, min)
  ) %>%
    mutate(
      matched_name = target_names[best_match_idx],
      matched_clean = target_clean[best_match_idx],
      similarity = 1 - best_match_dist,
      confident_match = best_match_dist <= max_dist
    )
  
  cat("Total source names:", length(source_names), "\n")
  cat("Confident matches (dist <=", max_dist, "):", 
      sum(results$confident_match), "\n")
  cat("Uncertain matches (need manual review):", 
      sum(!results$confident_match), "\n")
  
  return(results)
}

# ------------------------------------------------------------------------------
# review_uncertain_matches()
# Prints uncertain matches for manual verification
# ------------------------------------------------------------------------------
review_uncertain_matches <- function(match_results) {
  uncertain <- match_results %>%
    filter(!confident_match) %>%
    select(source_name, matched_name, similarity) %>%
    arrange(desc(similarity))
  
  if (nrow(uncertain) == 0) {
    cat("No uncertain matches to review.\n")
    return(invisible(NULL))
  }
  
  cat("\n--- Uncertain Matches (Manual Review Required) ---\n")
  cat("Review each pair and decide: match (Y) or no match (N)\n\n")
  
  for (i in 1:nrow(uncertain)) {
    cat(sprintf("[%d] Source: %-40s | Target: %-40s | Sim: %.3f\n",
                i, uncertain$source_name[i], uncertain$matched_name[i],
                uncertain$similarity[i]))
  }
  
  return(uncertain)
}
