# utils-scoring.R: 
#    helper functions + constants for calculating score of all unique values
#    in numeric vectors for strength of evidence towards being missing value encodings.

# Hardcoded default metric weighting, for determining each unique values score.
# Users can pass a similarly formatted list for custom parameters (in detect_missing).
WEIGHTS_DEFAULT <- list(
  known_code = 4,
  suspicious_pattern = 2,
  outside_range = 4,
  mad_extreme = 2,
  large_gap = 2,
  repeated_extreme = 2,
  common_central = -2
)

score_candidates <- function(
  x, 
  lower = -Inf, 
  upper = Inf, 
  scoring_thresholds = list(low = 1, moderate = 4, high = 7),
  known_codes = KNOWN_CODES_DEFAULT,
  scoring_weights = WEIGHTS_DEFAULT
) {
  x <- x[is.finite(x)]
  result <- statistical_evidence(x, lower, upper, known_codes)
  dist <- distribution_evidence(x)
  
  result$suspicious_pattern <- pattern_evidence(result$value)
  result$iqr_outlier <- dist$iqr_outlier
  result$large_gap <- dist$large_gap
  result$repeated_extreme <- dist$repeated_extreme
  result$mad_extreme <- !is.na(result$mad_distance) & result$mad_distance > 5
  result$common_central <- !is.na(result$mad_distance) &
    result$mad_distance <= 1 &
    result$frequency >= max(2, ceiling(0.05 * length(x)))

  result$score <- scoring_weights[[1]] * result$known_code +
                  scoring_weights[[2]] * result$suspicious_pattern +
                  scoring_weights[[3]] * result$outside_range +
                  scoring_weights[[4]] * result$mad_extreme +
                  scoring_weights[[5]] * result$large_gap +
                  scoring_weights[[6]] * result$repeated_extreme +
                  scoring_weights[[7]] * result$common_central
  
  result$classification <- ifelse(result$score >= scoring_thresholds$high, "High",
    ifelse(result$score >= scoring_thresholds$moderate, "Moderate",
    ifelse(result$score >= scoring_thresholds$low, "Low", "No evidence")))
  
  result[order(-result$score), ]
}
