#' Visualize Potential Hidden Missing Values
#'
#' Creates a bar chart of suspicious values and their evidence scores.
#'
#' @param result A data frame returned by detect_missing.
#' @return A ggplot object.
#' @export
#' @examples
#' x <- c(18:80, 999, 999, 777, -1)
#' result <- detect_missing(x, lower = 18, upper = 80)
#' plot_missing(result)
#' @importFrom rlang .data
plot_missing <- function(result) {
  if (nrow(result) == 0) stop("No suspicious values to plot.")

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
      x = "Suspicious Value", y = "Suspicion Score",
      fill = "Evidence Level") +
    ggplot2::theme_minimal(base_size = 14)
}
