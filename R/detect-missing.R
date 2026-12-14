WEIGHTS_DEFAULT <- list(
  known_code = 4,
  suspicious_pattern = 2,
  outside_range = 4,
  mad_extreme = 2,
  large_gap = 2,
  repeated_extreme = 2,
  common_central = -2
)

#' Detect Potential Non-NA-Encoded Missing Values
#'
#' Given a vector of numeric values, identifies suspicious numerical values using statistical evidence,
#' frequency analysis, numeric patterns and optional domain knowledge.
#'
#' @param x A numeric vector.
#' @param lower Minimum valid value. Defaults to negative infinity.
#' @param upper Maximum valid value. Defaults to positive infinity.
#' @param min_score Minimum reporting score. Defaults to 4.
#' @param known_codes Optional numeric vector of known missing codes.
#' @param scoring_weights Optional list of numeric weights matched to prespecified scoring metrics, which are used in 
#' judging the likelihood of a value being used to encode missing values. Default weights are stored as:
#' `list(known_code = 4, suspicious_pattern = 2, outside_range = 4, mad_extreme = 2, large_gap = 2, repeated_extreme = 2, common_central = -2)`.
#' @return A data frame of suspicious values, frequencies, evidence,
#' scores, classifications and explanatory reasons.
#' @details Scores are heuristic evidence, not probabilities.
#' Missing and infinite observations are excluded.
#' Flagged values require human review and are not automatically removed.
#' @importFrom stats median quantile
#' @export
#' @examples
#' x <- c(18:80, 999, 999, 777, -1)
#' detect_missing(x, lower = 18, upper = 80)
detect_missing <- function(x, lower = -Inf, upper = Inf, min_score = 4, known_codes = c(-1, -9, -99, -999, 999, 9999), scoring_weights = WEIGHTS_DEFAULT) {
  # Exception handling for params: check proper data types, assumptions hold for relation 
  # between params, optional list/vector params formatted correctly
  stopifnot(
    "'x' must be a vector of defined numerical values." = is.numeric(x) & !is.complex(x) & is.null(dim(x)) 
  )
  stopifnot(
    "'lower' must be a numeric value." = length(lower) == 1, 
    "'upper' must be a numeric value." = length(upper) == 1, 
    "'lower' must be less than 'upper'." = lower <= upper
  )
  stopifnot(
    "'min_score' must be a numeric value." = length(min_score) == 1, 
    "'min_score' must be finite." = is.finite(min_score), 
    "'min_score' must be greater than 0." = min_score >= 0
  )
  
  stopifnot(
    "'scoring_weights' must be a list." = is.list(scoring_weights),
    "'scoring_weights' should contain exactly 7 elements." = length(scoring_weights) == 7,
    "Invalid arguments passed to 'scoring_weights'." =  all(c(
      "known_code", "suspicious_pattern", "outside_range", 
      "mad_extreme", "large_gap", "repeated_extreme", "common_central"
    ) %in% names(scoring_weights)),
    "'scoring_weights' list values must be numeric." = "numeric" %in% sapply(scoring_weights, class) & length(unique(sapply(scoring_weights, class))) == 1
  )

  stopifnot(
    "'known_codes' must be a vector of numeric values." = is.numeric(known_codes) & is.null(dim(known_codes)), 
    "'known_codes' must not contain any complex numbers." = !is.complex(known_codes),
    "'known_codes' must contain finite values." = all(is.finite(known_codes))
  )
  
  if (!any(is.finite(x))) stop(
    "'x' must contain finite numerical observations."
  )

  result <- score_candidates(x, lower, upper, known_codes, scoring_weights)

  labels <- c(
    known_code = "Known missing code",
    suspicious_pattern = "Suspicious numeric pattern",
    outside_range = "Outside valid range",
    mad_extreme = "Extreme MAD distance",
    large_gap = "Large adjacent gap",
    repeated_extreme = "Repeated extreme value",
    common_central = "Common central value (penalty)"
  )

  result <- result[result$score >= min_score, ]
  result$reasons <- vapply(seq_len(nrow(result)), function(i) {
    flags <- unlist(result[i, names(labels)], use.names = FALSE)
    paste(labels[flags], collapse = "; ")
  }, character(1))

  rownames(result) <- NULL
  result
}
