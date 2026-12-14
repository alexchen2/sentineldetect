
test_that("Visualization returns a valid ggplot object", {
  x <- c(18:80, 999, 999, 777, -1)
  result <- detect_missing(x, lower = 18, upper = 80)

  expect_s3_class(plot_missing(result), "ggplot")
})

test_that("Empty detection results cannot be plotted", {
  result <- detect_missing(1:20)

  expect_error(plot_missing(result))
})
