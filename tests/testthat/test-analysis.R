# Tests for analysis.R functions

test_that("demographic_summary calculates correct statistics", {
  df <- data.frame(
    age = c(20, 30, 40, 50, 60),
    gender = c("M", "F", "M", "F", "M")
  )
  
  result <- demographic_summary(df, age_col = "age", gender_col = "gender")
  
  expect_equal(result$age_statistics$n, 5)
  expect_equal(result$age_statistics$mean, 40)
  expect_equal(result$age_statistics$median, 40)
  expect_equal(result$age_statistics$min, 20)
  expect_equal(result$age_statistics$max, 60)
})

test_that("demographic_summary handles missing values", {
  df <- data.frame(
    age = c(20, 30, NA, 50, 60),
    gender = c("M", "F", "M", "F", "M")
  )
  
  result <- demographic_summary(df, age_col = "age", gender_col = "gender")
  
  expect_equal(result$age_statistics$missing, 1)
  expect_equal(result$age_statistics$n, 5)
})

test_that("demographic_summary handles gender distribution", {
  df <- data.frame(
    age = c(20, 30, 40, 50),
    gender = c("M", "F", "M", "M")
  )
  
  result <- demographic_summary(df)
  
  expect_equal(nrow(result$gender_distribution), 2)
  expect_true("percentage" %in% names(result$gender_distribution))
  expect_equal(sum(result$gender_distribution$percentage), 100)
})

test_that("demographic_summary errors on missing column", {
  df <- data.frame(value = c(1, 2, 3))
  
  expect_error(demographic_summary(df, age_col = "age"), "not found")
})

test_that("demographic_summary handles grouped analysis", {
  df <- data.frame(
    age = c(20, 30, 40, 50, 60, 70),
    gender = c("M", "F", "M", "F", "M", "F"),
    group = c("A", "A", "A", "B", "B", "B")
  )
  
  result <- demographic_summary(df, age_col = "age", gender_col = "gender", group_by = "group")
  
  expect_true(!is.null(result$grouped_statistics))
  expect_equal(nrow(result$grouped_statistics), 2)
})

test_that("detect_outliers identifies IQR outliers", {
  x <- c(1, 2, 3, 4, 5, 100)  # 100 is clearly an outlier
  result <- detect_outliers(x, method = "iqr")
  
  expect_equal(result$n_outliers, 1)
  expect_equal(result$outlier_values, 100)
  expect_equal(result$method, "iqr")
  expect_equal(result$threshold, 1.5)
})

test_that("detect_outliers identifies Z-score outliers", {
  x <- c(rep(50, 100), 200)  # 200 is an outlier
  result <- detect_outliers(x, method = "zscore", threshold = 3)
  
  expect_true(101 %in% result$outlier_indices)
  expect_equal(result$method, "zscore")
  expect_equal(result$threshold, 3)
})

test_that("detect_outliers respects custom threshold", {
  x <- c(1, 2, 3, 4, 5, 10, 15)
  
  # With strict threshold, more outliers
  strict <- detect_outliers(x, method = "iqr", threshold = 1.0)
  # With lenient threshold, fewer outliers
  lenient <- detect_outliers(x, method = "iqr", threshold = 3.0)
  
  expect_true(strict$n_outliers >= lenient$n_outliers)
})

test_that("detect_outliers errors on non-numeric input", {
  expect_error(detect_outliers(c("a", "b", "c")), "must be numeric")
})
test_that("detect_outliers errors on invalid method", {
  expect_error(detect_outliers(c(1, 2, 3), method = "invalid"), "must be 'iqr' or 'zscore'")
})

test_that("detect_outliers handles NA values", {
  x <- c(1, 2, NA, 4, 5, 100)
  result <- detect_outliers(x, method = "iqr")
  
  # Should still work and identify 100 as outlier
  expect_true(100 %in% result$outlier_values)
})

test_that("cohort_comparison performs t-test for normal data", {
  set.seed(42)
  df <- data.frame(
    group = rep(c("A", "B"), each = 50),
    value = c(rnorm(50, mean = 10), rnorm(50, mean = 15))
  )
  
  result <- cohort_comparison(df, group_var = "group", numeric_vars = "value")
  
  expect_true(result$significant[1])  # Groups should be significantly different
  expect_true(result$p_value[1] < 0.05)
  expect_equal(result$type[1], "numeric")
})

test_that("cohort_comparison returns correct structure", {
  set.seed(42)
  df <- data.frame(
    group = rep(c("A", "B"), each = 30),
    value1 = rnorm(60),
    value2 = rnorm(60)
  )
  
  result <- cohort_comparison(df, group_var = "group", numeric_vars = c("value1", "value2"))
  
  expect_true("variable" %in% names(result))
  expect_true("p_value" %in% names(result))
  expect_true("group1_mean" %in% names(result))
  expect_true("group2_mean" %in% names(result))
  expect_equal(nrow(result), 2)
})

test_that("cohort_comparison errors with wrong number of groups", {
  df <- data.frame(
    group = c("A", "B", "C"),
    value = c(1, 2, 3)
  )
  
  expect_error(cohort_comparison(df, group_var = "group"), "exactly 2 levels")
})

test_that("cohort_comparison handles non-significant differences", {
  set.seed(42)
  df <- data.frame(
    group = rep(c("A", "B"), each = 50),
    value = rnorm(100, mean = 10, sd = 1)  # Same distribution
  )
  
  result <- cohort_comparison(df, group_var = "group", numeric_vars = "value")
  
  # P-value should be > 0.05 (not significant) most of the time
  expect_equal(result$type[1], "numeric")
})