# utils-metrics.R: helper functions for computing various metrics for each value's final
#                  score (grouped by pattern-matching, distribution, etc.)

KNOWN_CODES_DEFAULT <- c(-1, -9, -99, -999, 999, 9999, -2147483648, 2147483647)

# Extracts unique values from a vector, alongside their frequency + check if they appear in given list of sentinel values
candidate_summary <- function(
  x, 
  known_codes = KNOWN_CODES_DEFAULT
) {
  # Error handling for x
  stopifnot(is.numeric(x))

  # Filter out actual NAs, extract all unique values in x
  x <- x[!is.na(x)]
  values <- sort(unique(x))

  # Create df summary for all unique values, their freq in x, and if they match with hardcoded/given sentinel codes
  data.frame(
    value = values,
    frequency = tabulate(match(x, values), nbins = length(values)),
    known_code = values %in% known_codes
  )
}

# Checks numeric vector of values x if any unique value consists of 3+ repeated digits
pattern_evidence <- function(x) {
  result <- rep(FALSE, length(x))

  whole <- is.finite(x) & x == trunc(x)
  values <- sprintf("%.0f", abs(x[whole]))

  result[whole] <- grepl("^([0-9])\\1{2,}$", values, perl = TRUE)

  result
}

# Checks in x for observations with large adjacent gaps + abnormally high frequency & outlier detection w/ IQR
distribution_evidence <- function(x) {
  x <- x[is.finite(x)]
  result <- candidate_summary(x)

  result$iqr_outlier <- FALSE
  result$large_gap <- FALSE
  if (length(x) > 0) {
    q <- quantile(x, c(0.25, 0.75))
    iqr <- q[2] - q[1]
    if (iqr > 0) {
      result$iqr_outlier <- result$value < q[1] - 1.5 * iqr |
                            result$value > q[2] + 1.5 * iqr
    }
  }
  if (nrow(result) >= 3) {
    gaps <- diff(result$value)
    nearest <- pmin(c(Inf, gaps), c(gaps, Inf))
    result$large_gap <- nearest > 5 * median(gaps)
  }
  result$repeated_extreme <- result$large_gap & result$frequency >= 2 
  result
}

# Checks in x for observations outside user-specified expected range + MAD outlier detection
statistical_evidence <- function(
  x, 
  lower = -Inf, 
  upper = Inf, 
  known_codes = KNOWN_CODES_DEFAULT
) {
  x <- x[is.finite(x)]
  result <- candidate_summary(x, known_codes)

  center <- median(x, na.rm = TRUE)
  spread <- stats::mad(x, na.rm = TRUE)
  
  result$outside_range <- result$value < lower | result$value > upper
  result$mad_distance <- if (is.finite(spread) && spread > 0) {
    abs(result$value - center) / spread
  } else {
    rep(NA_real_, nrow(result))
  }
  result
}
