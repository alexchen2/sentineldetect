# ~~ candidate_summary() unit tests ~~
test_that("Candidate summary calculates frequencies and known codes correctly", {
  x <- c(10, 20, 20, 999, 999, 999, -1, NA, NaN)

  result <- candidate_summary(x)

  expect_equal(result$value, c(-1, 10, 20, 999))
  expect_equal(result$frequency, c(1L, 1L, 2L, 3L))
  expect_equal(result$known_code, c(TRUE, FALSE, FALSE, TRUE))
})

test_that("Custom known codes override the defaults", {
  x <- c(-1, 10, 10, 777, 999)

  result <- candidate_summary(x, known_codes = c(777))

  expect_equal(result$value, c(-1, 10, 777, 999))
  expect_equal(result$known_code, c(FALSE, FALSE, TRUE, FALSE))
})

test_that("Candidate summary handles constant and empty vectors", {
  constant <- candidate_summary(rep(50, 100))
  empty <- candidate_summary(numeric(0))

  expect_equal(constant$value, 50)
  expect_equal(constant$frequency, 100L)
  expect_equal(nrow(empty), 0)
})

test_that("Candidate summary rejects nonnumeric input", {
  expect_error(candidate_summary(c("1", "999")))
  expect_error(candidate_summary(factor(c(1, 999))))
})

# ~~ pattern_evidence() unit tests ~~
test_that("Repeated digit patterns are detected correctly", {
  x <- c(111, 222, 777, 888, 999, 1111, 99999)

  expect_true(all(pattern_evidence(x)))
})

test_that("Negative repeated digit patterns are detected", {
  x <- c(-111, -777, -888, -999, -9999)

  expect_true(all(pattern_evidence(x)))
})

test_that("Nonrepeated and short digit patterns are rejected", {
  x <- c(1, 9, 11, 77, 99, 123, 998, 9998)

  expect_false(any(pattern_evidence(x)))
})

test_that("Decimal and nonfinite values are ignored", {
  x <- c(777, 777.5, -999, -999.9, NA, NaN, Inf, -Inf)

  expect_equal(
    pattern_evidence(x),
    c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE)
  )
})

test_that("Pattern evidence preserves input length", {
  x <- c(999, NA, 123, -888, Inf)

  result <- pattern_evidence(x)

  expect_length(result, length(x))
  expect_type(result, "logical")
})

# ~~ distribution_evidence() unit tests ~~ 
test_that("IQR outliers are identified correctly", {
  x <- c(1:20, 100)

  result <- distribution_evidence(x)

  expect_true(result$iqr_outlier[result$value == 100])
  expect_false(any(result$iqr_outlier[result$value %in% 1:20]))
})

test_that("Large adjacent gaps are detected correctly", {
  x <- c(1:20, 100)

  result <- distribution_evidence(x)

  expect_true(result$large_gap[result$value == 100])
  expect_false(any(result$large_gap[result$value %in% 1:20]))
})

test_that("Repeated isolated values are identified correctly", {
  x <- c(1:20, rep(100, 5))

  result <- distribution_evidence(x)

  expect_true(result$large_gap[result$value == 100])
  expect_true(result$repeated_extreme[result$value == 100])
  expect_equal(result$frequency[result$value == 100], 5L)
})

test_that("Single isolated values are not repeated extremes", {
  x <- c(1:20, 100)

  result <- distribution_evidence(x)

  expect_true(result$large_gap[result$value == 100])
  expect_false(result$repeated_extreme[result$value == 100])
})

# ~~ statistical_evidence() tests ~~
test_that("Values outside specified bounds are flagged", {
  x <- c(-5, 10, 20, 30, 40, 100)

  result <- statistical_evidence(x, lower = 0, upper = 50)

  expect_true(result$outside_range[result$value == -5])
  expect_true(result$outside_range[result$value == 100])
  expect_false(any(result$outside_range[result$value %in% c(10, 20, 30, 40)]))
})

test_that("Values exactly on range boundaries are valid", {
  x <- c(0, 10, 20, 50)

  result <- statistical_evidence(x, lower = 0, upper = 50)

  expect_false(any(result$outside_range))
})

test_that("MAD distance is calculated correctly", {
  x <- c(1, 2, 3, 4, 5)

  result <- statistical_evidence(x)

  expected <- abs(result$value - median(x)) / stats::mad(x)

  expect_equal(result$mad_distance, expected)
  expect_equal(result$mad_distance[result$value == 3], 0)
})

test_that("MAD distance is symmetric around the median", {
  x <- c(1, 2, 3, 4, 5)

  result <- statistical_evidence(x)

  expect_equal(
    result$mad_distance[result$value == 1],
    result$mad_distance[result$value == 5]
  )
})

test_that("Zero MAD produces missing distance scores", {
  x <- c(rep(10, 100), 999)

  result <- statistical_evidence(x)

  expect_true(all(is.na(result$mad_distance)))
})

test_that("Custom known codes are passed to candidate summary", {
  x <- c(-1, 10, 20, 777, 999)

  result <- statistical_evidence(x, known_codes = 777)

  expect_equal(
    result$known_code,
    c(FALSE, FALSE, FALSE, TRUE, FALSE)
  )
})

test_that("statistical_evidence() excludes nonfinite observations", {
  x <- c(1:20, 999, NA, NaN, Inf, -Inf)

  result <- statistical_evidence(x)

  expect_equal(result$value, c(1:20, 999))
  expect_true(all(is.finite(result$value)))
})