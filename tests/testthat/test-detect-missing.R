
test_that("Known sentinel values are detected correctly", {
  set.seed(123)
  x <- sample(18:80, 100, replace = TRUE)

  x[1:4] <- 999
  x[5:7] <- -1
  x[8:9] <- 777
  x[10] <- NA_real_

  result <- detect_missing(
    x, lower = 18, upper = 80,
    known_codes = c(-1, 999)
  )

  expect_equal(result$value, c(999, -1, 777)) 
  expect_equal(result$frequency, c(4, 3, 2))  
  expect_equal(result$score, c(16, 12, 12))   
  expect_true(all(result$classification == "High"))
})

test_that("Numeric patterns handle decimals and missing values", {

  x <- c(777, -999, 25.5, 77, 111, 777.5, NA, Inf)

  expect_equal(
    pattern_evidence(x),
    c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)
  )
})

test_that("Clean numerical data produces no false alarms in a simple case", {

  result <- detect_missing(1:20)

  expect_equal(nrow(result), 0)
})

test_that("Constant data is handled safely", {

  result <- detect_missing(rep(50, 100))

  expect_equal(nrow(result), 0)
})

test_that("Explicit missing and infinite values are excluded", {

  x <- c(1:20, 999, 999, NA, NaN, Inf, -Inf)
  expect_true(999 %in% detect_missing(x)$value)

  expect_identical(
    detect_missing(x),
    detect_missing(c(1:20, 999, 999))
  )
})

test_that("Invalid inputs produce errors", {
  expect_error(detect_missing(character(10)))
  expect_error(detect_missing(numeric(0)))
  expect_error(detect_missing(c(NA_real_, Inf)))
  expect_error(detect_missing(1:20, lower = 80, upper = 18))
  expect_error(detect_missing(1:20, min_score = -1))
})

test_that("Known sentinel codes are optional and customizable", {

  x <- 1:30

  automatic <- detect_missing(x)

  assisted <- detect_missing(x, known_codes = c(30))

  expect_false(30 %in% automatic$value)
  expect_true(30 %in% assisted$value)
})

test_that("Higher thresholds return a subset of lower-threshold results", {
  x <- c(1:100, 999, 999, 777, -99)

  low <- detect_missing(x, min_score = 2)
  high <- detect_missing(x, min_score = 6)

  expect_true(all(high$value %in% low$value))
})

test_that("Custom scoring thresholds are passed to scoring function", {
  x <- c(1:20, 999, 999)

  result <- detect_missing(
    x,
    scoring_thresholds = list(
      low = 1,
      moderate = 10,
      high = 15
    )
  )

  candidate <- result[result$value == 999, ]

  expect_equal(candidate$score, 12)
  expect_equal(candidate$classification, "Moderate")
})


test_that("Custom thresholds do not change which candidates are flagged", {
  x <- c(1:20, 999, 999)

  default <- detect_missing(x)

  custom <- detect_missing(
    x,
    scoring_thresholds = list(
      low = 5,
      moderate = 10,
      high = 15
    )
  )

  expect_equal(default$value, custom$value)
  expect_equal(default$score, custom$score)
})


test_that("Invalid scoring threshold configurations produce errors", {
  x <- 1:20

  expect_error(
    detect_missing(
      x,
      scoring_thresholds = c(1, 4, 7)
    )
  )

  expect_error(
    detect_missing(
      x,
      scoring_thresholds = list(low = 1, moderate = 7, high = 4)
    )
  )

  expect_error(
    detect_missing(
      x,
      scoring_thresholds = list(low = 1, moderate = 4)
    )
  )

  expect_error(
    detect_missing(
      x,
      scoring_thresholds = list(low = 1, moderate = 4, high = "7")
    )
  )

  expect_error(
    detect_missing(
      x,
      scoring_thresholds = list(low = 1, moderate = 4, high = Inf)
    )
  )

  expect_error(
    detect_missing(
      x,
      scoring_thresholds = list(low = c(1, 2), moderate = 4, high = 7)
    )
  )
})
