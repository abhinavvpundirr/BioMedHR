# Tests for data_processing.R functions

test_that("normalize_names handles basic cases", {
  input <- c("  John Smith ", "JANE DOE", "bob wilson")
  result <- normalize_names(input)
  

  expect_equal(result, c("JOHN SMITH", "JANE DOE", "BOB WILSON"))
  expect_type(result, "character")
  expect_length(result, 3)
})

test_that("normalize_names removes titles when requested", {
  input <- c("Dr. John Smith", "Mr. Bob Wilson", "Mrs. Jane Doe")
  
  result_with_removal <- normalize_names(input, remove_titles = TRUE)
  expect_equal(result_with_removal, c("JOHN SMITH", "BOB WILSON", "JANE DOE"))
  
  result_without_removal <- normalize_names(input, remove_titles = FALSE)
  expect_true(all(grepl("^(DR|MR|MRS)", result_without_removal)))
})

test_that("normalize_names errors on non-character input", {
  expect_error(normalize_names(123), "must be a character vector")
  expect_error(normalize_names(NULL), "must be a character vector")
})

test_that("validate_dates handles multiple formats", {
  input <- c("2023-01-15", "01/20/2023", "15-03-2023")
  result <- validate_dates(input)
  
  expect_equal(result$n_valid, 3)
  expect_equal(result$n_invalid, 0)
  expect_length(result$invalid_indices, 0)
})

test_that("validate_dates identifies invalid dates", {
  input <- c("2023-01-15", "invalid", "not-a-date")
  result <- validate_dates(input)
  
  expect_equal(result$n_invalid, 2)
  expect_equal(result$invalid_indices, c(2, 3))
})

test_that("validate_dates flags future dates when requested", {
  future_date <- as.character(Sys.Date() + 365)
  input <- c("2023-01-15", future_date)
  
  result_flag <- validate_dates(input, flag_future = TRUE)
  expect_true(2 %in% result_flag$invalid_indices)
  
  result_no_flag <- validate_dates(input, flag_future = FALSE)
  expect_false(2 %in% result_no_flag$invalid_indices)
})

test_that("calculate_age returns correct ages", {
  # Create a DOB that's exactly 30 years ago
  dob <- as.character(Sys.Date() - lubridate::years(30))
  result <- calculate_age(dob)
  
  expect_equal(result, 30)
})

test_that("calculate_age handles edge cases", {
  # Test with NA
  result_na <- calculate_age(NA)
  expect_true(is.na(result_na))
  
  # Test with future date (should return NA)
  future_dob <- as.character(Sys.Date() + 365)
  result_future <- calculate_age(future_dob)
  expect_true(is.na(result_future))
})

test_that("calculate_age categorizes correctly", {
  dob <- as.character(Sys.Date() - lubridate::years(c(1, 10, 25, 60, 85)))
  result <- calculate_age(dob, categorize = TRUE)
  
  expect_s3_class(result, "factor")
  expect_equal(as.character(result), c("Infant", "Child", "Young Adult", "Middle Age", "Elderly"))
})

test_that("clean_health_records removes placeholders", {
  df <- data.frame(
    name = c("John Doe", "UNKNOWN", "Jane Smith", "TEST"),
    value = c(1, 2, 3, 4),
    stringsAsFactors = FALSE
  )
  
  result <- clean_health_records(df, name_cols = "name")
  report <- attr(result, "cleaning_report")
  
  expect_equal(nrow(result), 2)
  expect_equal(report$placeholders_removed, 2)
})

test_that("clean_health_records normalizes names", {
  df <- data.frame(
    name = c("  john doe  ", "JANE SMITH"),
    value = c(1, 2),
    stringsAsFactors = FALSE
  )
  
  result <- clean_health_records(df, name_cols = "name", remove_placeholders = FALSE)
  
  expect_equal(result$name[1], "JOHN DOE")
  expect_equal(result$name[2], "JANE SMITH")
})

test_that("clean_health_records errors on non-dataframe", {
  expect_error(clean_health_records("not a dataframe"), "must be a data frame")
})

test_that("clean_health_records returns cleaning report", {
  df <- data.frame(
    name = c("John Doe", "Jane Smith"),
    value = c(1, 2),
    stringsAsFactors = FALSE
  )
  
  result <- clean_health_records(df)
  report <- attr(result, "cleaning_report")
  
  expect_type(report, "list")
  expect_true("original_rows" %in% names(report))
  expect_true("final_rows" %in% names(report))
})