WEIGHTS_DEFAULT <- list(
  known_code = 4,
  suspicious_pattern = 2,
  outside_range = 4,
  mad_extreme = 2,
  large_gap = 2,
  repeated_extreme = 2,
  common_central = -2
)

#' Detect Potential Hidden Missing Values
#'
#' Given a vector of numeric values, this function flags observations that show evidence of being encodings for 
#' missing values ("sentinel values"), using a combination of metrics like outlier detection and abnormal frequency in the data.
#'
#' @param x A numeric vector.
#' @param lower Optional minimum bound for range of expected values for the data (default is -Inf).
#' @param upper Optional maximum bound for range of expected values for the data (default is Inf).
#' @param min_score Optional minimum score requirement to flag values with (default is 4).
#' @param known_codes Numeric vector of known missing codes (default is `c(-1, -9, -99, -999, 999, 9999, -2147483648, 2147483647)``).
#' @param scoring_thresholds Optional list of three numeric values for thresholds categorizing low, moderate, and high evidence cases.
#' Default weights are: `list(low = 1, moderate = 4, high = 7)`
#' @param scoring_weights Optional list of numeric weights matched to prespecified scoring metrics, which are used in 
#' judging the likelihood of a value being a sentinel value. Default weights are:
#' `list(known_code = 4, suspicious_pattern = 2, outside_range = 4, mad_extreme = 2, large_gap = 2, repeated_extreme = 2, common_central = -2)`.
#' @return A data frame containing flagged values with their frequencies, each passed/failed metric,
#' final evidence-based scores, classifications, and most relevant passed metrics.
#' @details Note that the function only aims to flag values that show evidence towards being sentinel values. There is no
#' guarantee that they are, however. Due to the limitations of currently implemented internal metrics, this function may be 
#' subject to some error, depending on various aspects of the data (degree of distribution skewness, overlapping values, etc.). 
#' It is recommended to verify flagged results in the data manually afterwards.
#' @importFrom stats median quantile
#' @export
#' @examples  
#' ## Default use case
#' x <- c(17:81, rep(727, 10), -1, -1)
#' detect_missing(x)                           #> detects -1, 727
#' 
#' ## Specify expected lower/upper bounds for the sample data
#' detect_missing(x, lower = 18, upper = 80)   #> detects -1, 727, 17, 81
#' 
#' ## Provide a custom minimum score threshold for flagging values;
#' ## this increases or decreases overall sensitivity of the scoring system.
#' detect_missing(                             #> only detects high-evidence classified values -1, 727
#'   x, 
#'   lower = 18, 
#'   upper = 80, 
#'   min_score = 7
#' ) 
#' 
#' ## Provide a custom list of known sentinel codes. This can be used to check for their 
#' ## presence in the data:
#' detect_missing(x, known_codes = c(-1, 20))  #> detects -1, 727, 20
#' 
#' ## Provide custom weighting for scoring metrics. 
#' ## This can be useful if you want an emphasis on checking values using 
#' ## certain metrics over others, i.e. MAD outlier detection over frequency of values
#' custom_weights <- list(
#'   known_code = 0,
#'   suspicious_pattern = 2,
#'   outside_range = 1,
#'   mad_extreme = 5,
#'   large_gap = 1,
#'   repeated_extreme = 1,
#'   common_central = -2
#' )
#' detect_missing(                             #> only detects 727, instead of -1 as well
#'   x, 
#'   scoring_weights = custom_weights
#' )
#' 
#' ## Provide custom thresholds for categorizing potential sentinel values by evidence score.
#' ## This can be helpful if you want to adjust the sensitivity of each classification level (low, moderate, high).
#' custom_thresholds <- list(
#'   low = 1,
#'   moderate = 5,
#'   high = 10
#' )
#' detect_missing(                             #> classifies 727 (score 8) as moderate (8 >= 5), instead of high (8 < 10)
#'   x, 
#'   scoring_thresholds = custom_thresholds
#' )
detect_missing <- function(
  x, 
  lower = -Inf, 
  upper = Inf, 
  min_score = 4, 
  scoring_thresholds = list(
    low = 1,
    moderate = 4,
    high = 7
  ),
  known_codes = KNOWN_CODES_DEFAULT, 
  scoring_weights = WEIGHTS_DEFAULT
) {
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
    "'scoring_thresholds' must be a list." = is.list(scoring_thresholds),
    "Invalid arguments passed to 'scoring_thresholds'." = all(c(
      "low", "moderate", "high"
    ) %in% names(scoring_thresholds)),
    "Each custom scoring threshold must be a singular numeric value." = length(scoring_thresholds$low) == 1 & length(scoring_thresholds$moderate) == 1 & length(scoring_thresholds$high) == 1,
    "Custom scoring thresholds must be numeric values." = "numeric" %in% sapply(
      scoring_thresholds, class
    ) & length(unique(sapply(scoring_thresholds, class))) == 1,
    "Custom scoring thresholds must be formatted such that low < moderate < high." = (
      scoring_thresholds$low < scoring_thresholds$moderate &
        scoring_thresholds$moderate < scoring_thresholds$high &
        -Inf < scoring_thresholds$low &
        scoring_thresholds$high < Inf
    )
  )

  stopifnot(
    "'known_codes' must be a vector of numeric values." = is.numeric(known_codes) & is.null(dim(known_codes)), 
    "'known_codes' must not contain any complex numbers." = !is.complex(known_codes),
    "'known_codes' must contain finite values." = all(is.finite(known_codes))
  )
  
  if (!any(is.finite(x))) stop(
    "'x' must contain finite numerical observations."
  )

  result <- score_candidates(x, lower, upper, scoring_thresholds, known_codes, scoring_weights)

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
