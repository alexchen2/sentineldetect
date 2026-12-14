#' Visualize Potential Hidden Missing Values
#'
#' Given output from 'detect_missing()', creates a bar chart plotting suspected values 
#' representing missing data, and their corresponding evidence scores (from 0 to infinity).
#' By default, only observations with scores above four are plotted; this can be adjusted
#' through 'detect_missing()' by passing a custom numerical param 'min_score' different from 4.
#' 
#' Low-evidence values (1 <= score < 4) are shown as blue bars, moderate-evidence values (4 <= score < 7)
#' are displayed as orange, and high-evidence values (score >= 7) are shown in red. A vertical cutoff
#' line is displayed at x = 7 to distinguish high-evidence observations from the rest.
#'
#' @param result Data frame output returned from detect_missing().
#' @return A ggplot object.
#' @export
#' @examples
#' # Given sample data x
#' x <- c(18:80, 999, 999, 777, -1, -1)
#' result <- detect_missing(x)
#' plot_missing(result)
#' @importFrom rlang .data
plot_missing <- function(result) {
  stopifnot(
    "No suspicious values to plot." = nrow(result) > 0,
    "Incorrect dataframe input format. Ensure that you are passing output from detect_missing()." = all(c(
      "value", "frequency", "known_code", 
      "outside_range", "mad_distance", "suspicious_pattern", 
      "iqr_outlier", "large_gap", "repeated_extreme", 
      "common_central", "score", "classification", "reasons"
    ) %in% names(result))
  )

  result$label <- factor(as.character(result$value),
    levels = as.character(result$value[order(result$score)]))

  ggplot2::ggplot(result, ggplot2::aes(
    x = .data$label, y = .data$score,
    fill = .data$classification)) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = .data$score), hjust = -0.3) +
    ggplot2::geom_hline(yintercept = 7, linetype = "dashed") +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = c(
      "High" = "firebrick",
      "Moderate" = "orange",
      "Low" = "steelblue",
      "No evidence" = "grey70")) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) +
    ggplot2::labs(title = "Hidden Missing Value Detection",
      x = "Flagged Observations", y = "Scores",
      fill = "Evidence Level") +
    ggplot2::theme_minimal(base_size = 14)
}
