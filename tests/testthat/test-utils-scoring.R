# ~~ Unit tests for score_candidate in utils-scoring.R ~~
test_that("Known sentinel codes receive correct scores", {
  x <- c(1:20, 999, 999)

  result <- score_candidates(x)
  candidate <- result[result$value == 999, ]

  expect_equal(candidate$score, 12)
  expect_equal(candidate$classification, "High")
  expect_true(candidate$known_code)
  expect_true(candidate$suspicious_pattern)
  expect_true(candidate$large_gap)
  expect_true(candidate$repeated_extreme)
})


test_that("Custom scoring weights override defaults", {
  x <- c(1:20, 999, 999)

  weights <- WEIGHTS_DEFAULT
  weights$known_code <- 10

  result <- score_candidates(x, scoring_weights = weights)
  candidate <- result[result$value == 999, ]

  expect_equal(candidate$score, 18)
  expect_equal(candidate$classification, "High")
})


test_that("Classification thresholds are applied correctly", {
  x <- c(1:20, 999)

  weights <- WEIGHTS_DEFAULT
  weights$known_code <- 0
  weights$suspicious_pattern <- 0
  weights$outside_range <- 0
  weights$mad_extreme <- 0
  weights$large_gap <- 1
  weights$repeated_extreme <- 0
  weights$common_central <- 0

  result <- score_candidates(x, scoring_weights = weights)
  candidate <- result[result$value == 999, ]

  expect_equal(candidate$score, 1)
  expect_equal(candidate$classification, "Low")
})


test_that("Repeated isolated values receive additional points", {
  x <- c(1:20, 100, 100)
  result <- score_candidates(x)
  candidate <- result[result$value == 100, ]

  expect_true(candidate$large_gap)
  expect_true(candidate$repeated_extreme)
  expect_equal(candidate$score, 6)
  expect_equal(candidate$classification, "Moderate")
})

test_that("Common central values receive a penalty", {
  x <- rep(1:20, each = 10)
  result <- score_candidates(x)
  candidate <- result[result$value == 10, ]

  expect_true(candidate$common_central)
  expect_equal(candidate$score, -2)
  expect_equal(candidate$classification, "No evidence")
})

test_that("Candidates are sorted by descending score", {
  x <- c(1:20, 999, 999, -1)
  result <- score_candidates(x)

  expect_true(all(diff(result$score) <= 0))
})

test_that("Default scoring thresholds classify candidates correctly", {
  x <- c(1:20, 999, 999)

  result <- score_candidates(x)

  candidate <- result[result$value == 999, ]

  expect_equal(candidate$score, 12)
  expect_equal(candidate$classification, "High")
})

test_that("Custom scoring thresholds change classifications", {
  x <- c(1:20, 999, 999)
  custom_thresholds <- list(
    low = 1,
    moderate = 10,
    high = 15
  )
  result <- score_candidates(
    x,
    scoring_thresholds = custom_thresholds
  )
  candidate <- result[result$value == 999, ]

  expect_equal(candidate$score, 12)
  expect_equal(candidate$classification, "Moderate")
})

test_that("Custom scoring thresholds do not affect candidate scores", {
  x <- c(1:20, 999, 999)
  default <- score_candidates(x)
  custom <- score_candidates(
    x,
    scoring_thresholds = list(
      low = 5,
      moderate = 10,
      high = 15
    )
  )

  expect_equal(default$value, custom$value)
  expect_equal(default$score, custom$score)
  expect_false(identical(default$classification, custom$classification))
})

test_that("Classification thresholds are inclusive", {
  x <- c(1:20, 999, 999)
  result <- score_candidates(
    x,
    scoring_thresholds = list(
      low = 1,
      moderate = 8,
      high = 12
    )
  )
  candidate <- result[result$value == 999, ]

  expect_equal(candidate$score, 12)
  expect_equal(candidate$classification, "High")
})