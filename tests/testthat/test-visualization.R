# Tests for visualization.R functions

test_that("plot_age_distribution returns ggplot object", {
  ages <- c(25, 30, 35, 40, 45, 50, 55, 60, 65, 70)
  result <- plot_age_distribution(ages)
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_age_distribution respects parameters", {
  ages <- c(25, 30, 35, 40, 45, 50, 55, 60, 65, 70)
  result <- plot_age_distribution(
    ages, 
    title = "Test Title",
    show_density = FALSE,
    show_stats = FALSE
  )
  
  expect_s3_class(result, "ggplot")
  expect_equal(result$labels$title, "Test Title")
})

test_that("plot_age_distribution handles custom colors", {
  ages <- c(25, 30, 35, 40, 45, 50)
  result <- plot_age_distribution(ages, fill_color = "#e74c3c")
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_age_distribution handles NA values", {
  ages <- c(25, 30, NA, 40, 45, NA, 55)
  result <- plot_age_distribution(ages)
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_gender_distribution returns ggplot object", {
  genders <- c("M", "F", "M", "F", "M", "M", "F", "F")
  result <- plot_gender_distribution(genders)
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_gender_distribution handles custom title", {
  genders <- c("M", "F", "M", "F", "M")
  result <- plot_gender_distribution(genders, title = "Custom Gender Title")
  
  expect_s3_class(result, "ggplot")
  expect_equal(result$labels$title, "Custom Gender Title")
})

test_that("plot_gender_distribution handles custom colors", {
  genders <- c("Male", "Female", "Male", "Female")
  custom_colors <- c("Male" = "#1f77b4", "Female" = "#ff7f0e")
  result <- plot_gender_distribution(genders, colors = custom_colors)
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_gender_distribution handles multiple categories", {
  genders <- c("M", "F", "Other", "M", "F", "Other", "Unknown")
  result <- plot_gender_distribution(genders)
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_correlation_heatmap returns ggplot object", {
  set.seed(42)
  df <- data.frame(
    a = rnorm(100),
    b = rnorm(100),
    c = rnorm(100)
  )
  result <- plot_correlation_heatmap(df)
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_correlation_heatmap handles specific variables", {
  set.seed(42)
  df <- data.frame(
    var1 = rnorm(100),
    var2 = rnorm(100),
    var3 = rnorm(100),
    category = sample(c("A", "B"), 100, replace = TRUE)
  )
  
  result <- plot_correlation_heatmap(df, numeric_vars = c("var1", "var2"))
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_correlation_heatmap supports different methods", {
  set.seed(42)
  df <- data.frame(
    a = rnorm(100),
    b = rnorm(100)
  )
  
  result_pearson <- plot_correlation_heatmap(df, method = "pearson")
  result_spearman <- plot_correlation_heatmap(df, method = "spearman")
  
  expect_s3_class(result_pearson, "ggplot")
  expect_s3_class(result_spearman, "ggplot")
})

test_that("plot_time_series returns ggplot object", {
  df <- data.frame(
    date = seq(Sys.Date() - 30, Sys.Date(), by = "day"),
    value = rnorm(31, mean = 100, sd = 10)
  )
  result <- plot_time_series(df, date_col = "date", value_col = "value")
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_time_series handles custom title", {
  df <- data.frame(
    date = seq(Sys.Date() - 10, Sys.Date(), by = "day"),
    value = rnorm(11, mean = 50)
  )
  result <- plot_time_series(df, date_col = "date", value_col = "value", 
                             title = "Custom Time Series")
  
  expect_s3_class(result, "ggplot")
  expect_equal(result$labels$title, "Custom Time Series")
})

test_that("plot_time_series handles grouping", {
  df <- data.frame(
    date = rep(seq(Sys.Date() - 10, Sys.Date(), by = "day"), 2),
    value = rnorm(22, mean = 50),
    group = rep(c("A", "B"), each = 11)
  )
  result <- plot_time_series(df, date_col = "date", value_col = "value", 
                             group_col = "group")
  
  expect_s3_class(result, "ggplot")
})

test_that("plot_time_series handles smooth parameter", {
  df <- data.frame(
    date = seq(Sys.Date() - 30, Sys.Date(), by = "day"),
    value = rnorm(31, mean = 100)
  )
  
  result_smooth <- plot_time_series(df, date_col = "date", value_col = "value", smooth = TRUE)
  result_no_smooth <- plot_time_series(df, date_col = "date", value_col = "value", smooth = FALSE)
  
  expect_s3_class(result_smooth, "ggplot")
  expect_s3_class(result_no_smooth, "ggplot")
})