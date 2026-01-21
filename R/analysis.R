#' Generate Demographic Summary Statistics
#'
#' Calculates comprehensive demographic statistics for a patient cohort
#' including age distribution, gender breakdown, and geographic distribution.
#'
#' @param df A data frame containing patient demographics
#' @param age_col Name of the age column
#' @param gender_col Name of the gender column
#' @param group_by Optional grouping variable for stratified analysis
#'
#' @return A list containing demographic summary statistics
#' @export
#'
#' @examples
#' df <- data.frame(
#'   age = c(25, 34, 45, 67, 23, 56),
#'   gender = c("M", "F", "F", "M", "F", "M")
#' )
#' demographic_summary(df, age_col = "age", gender_col = "gender")
demographic_summary <- function(df, age_col = "age", gender_col = "gender", 
                                 group_by = NULL) {
  if (!age_col %in% names(df)) {
    stop(paste("Column", age_col, "not found in data frame"), call. = FALSE)
  }
  
  ages <- df[[age_col]]
  
  # Age statistics
  age_stats <- list(
    n = length(ages),
    mean = mean(ages, na.rm = TRUE),
    median = median(ages, na.rm = TRUE),
    sd = sd(ages, na.rm = TRUE),
    min = min(ages, na.rm = TRUE),
    max = max(ages, na.rm = TRUE),
    q25 = quantile(ages, 0.25, na.rm = TRUE),
    q75 = quantile(ages, 0.75, na.rm = TRUE),
    missing = sum(is.na(ages))
  )
  
  # Gender distribution
  gender_dist <- NULL
  if (gender_col %in% names(df)) {
    gender_dist <- df |>
      dplyr::count(.data[[gender_col]]) |>
      dplyr::mutate(
        percentage = n / sum(n) * 100
      )
  }
  
  # Age distribution by category
  age_categories <- calculate_age(
    Sys.Date() - lubridate::years(ages), 
    categorize = TRUE
  )
  age_dist <- table(age_categories)
  
  # Grouped analysis
  grouped_stats <- NULL
  if (!is.null(group_by) && group_by %in% names(df)) {
    grouped_stats <- df |>
      dplyr::group_by(.data[[group_by]]) |>
      dplyr::summarise(
        n = dplyr::n(),
        mean_age = mean(.data[[age_col]], na.rm = TRUE),
        median_age = median(.data[[age_col]], na.rm = TRUE),
        sd_age = sd(.data[[age_col]], na.rm = TRUE),
        .groups = "drop"
      )
  }
  
  list(
    age_statistics = age_stats,
    gender_distribution = gender_dist,
    age_distribution = age_dist,
    grouped_statistics = grouped_stats
  )
}

#' Detect Outliers in Numeric Data
#'
#' Identifies outliers using IQR method or Z-score method.
#'
#' @param x A numeric vector
#' @param method Either "iqr" or "zscore"
#' @param threshold For IQR: multiplier (default 1.5), for Z-score: threshold (default 3)
#'
#' @return A list with outlier indices, values, and bounds
#' @export
#'
#' @examples
#' detect_outliers(c(1, 2, 3, 4, 5, 100, 2, 3))
detect_outliers <- function(x, method = "iqr", threshold = NULL) {
  if (!is.numeric(x)) {
    stop("Input must be numeric", call. = FALSE)
  }
  
  x_clean <- x[!is.na(x)]
  
  if (method == "iqr") {
    threshold <- threshold %||% 1.5
    q1 <- quantile(x_clean, 0.25)
    q3 <- quantile(x_clean, 0.75)
    iqr <- q3 - q1
    lower <- q1 - threshold * iqr
    upper <- q3 + threshold * iqr
    
    outlier_idx <- which(x < lower | x > upper)
    
  } else if (method == "zscore") {
    threshold <- threshold %||% 3
    z_scores <- abs(scale(x))
    lower <- mean(x_clean) - threshold * sd(x_clean)
    upper <- mean(x_clean) + threshold * sd(x_clean)
    
    outlier_idx <- which(z_scores > threshold)
    
  } else {
    stop("Method must be 'iqr' or 'zscore'", call. = FALSE)
  }
  
  list(
    outlier_indices = outlier_idx,
    outlier_values = x[outlier_idx],
    n_outliers = length(outlier_idx),
    lower_bound = lower,
    upper_bound = upper,
    method = method,
    threshold = threshold
  )
}

#' Perform Cohort Comparison Analysis
#'
#' Compares two cohorts on specified variables with appropriate
#' statistical tests based on variable types.
#'
#' @param df A data frame
#' @param group_var Name of the grouping variable (must have 2 levels)
#' @param numeric_vars Character vector of numeric variable names
#' @param categorical_vars Character vector of categorical variable names
#'
#' @return A data frame with comparison results and p-values
#' @export
cohort_comparison <- function(df, group_var, numeric_vars = NULL, 
                               categorical_vars = NULL) {
  
  groups <- unique(df[[group_var]])
  if (length(groups) != 2) {
    stop("Group variable must have exactly 2 levels", call. = FALSE)
  }
  
  results <- list()
  
  # Numeric comparisons (t-test or Wilcoxon)
  if (!is.null(numeric_vars)) {
    numeric_results <- purrr::map_dfr(numeric_vars, function(var) {
      group1 <- df[df[[group_var]] == groups[1], var, drop = TRUE]
      group2 <- df[df[[group_var]] == groups[2], var, drop = TRUE]
      
      # Shapiro-Wilk test for normality
      normal1 <- tryCatch(
        shapiro.test(sample(group1, min(50, length(group1))))$p.value > 0.05,
        error = function(e) FALSE
      )
      normal2 <- tryCatch(
        shapiro.test(sample(group2, min(50, length(group2))))$p.value > 0.05,
        error = function(e) FALSE
      )
      
      if (normal1 && normal2) {
        test <- t.test(group1, group2)
        test_name <- "t-test"
      } else {
        test <- wilcox.test(group1, group2)
        test_name <- "Wilcoxon"
      }
      
      data.frame(
        variable = var,
        type = "numeric",
        group1_mean = mean(group1, na.rm = TRUE),
        group2_mean = mean(group2, na.rm = TRUE),
        test = test_name,
        p_value = test$p.value,
        significant = test$p.value < 0.05
      )
    })
    results$numeric <- numeric_results
  }
  
  # Categorical comparisons (Chi-square or Fisher's exact)
  if (!is.null(categorical_vars)) {
    categorical_results <- purrr::map_dfr(categorical_vars, function(var) {
      tbl <- table(df[[group_var]], df[[var]])
      
      # Use Fisher's exact if any expected count < 5
      expected <- chisq.test(tbl)$expected
      if (any(expected < 5)) {
        test <- fisher.test(tbl, simulate.p.value = TRUE)
        test_name <- "Fisher's Exact"
      } else {
        test <- chisq.test(tbl)
        test_name <- "Chi-square"
      }
      
      data.frame(
        variable = var,
        type = "categorical",
        test = test_name,
        p_value = test$p.value,
        significant = test$p.value < 0.05
      )
    })
    results$categorical <- categorical_results
  }
  
  dplyr::bind_rows(results)
}