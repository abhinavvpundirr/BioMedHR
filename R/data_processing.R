#' Normalize Patient Names
#'
#' Standardizes patient name fields by converting to uppercase, removing
#' extra whitespace, and handling common variations.
#'
#' @param names A character vector of patient names
#' @param remove_titles Logical, whether to remove titles like Dr., Mr., Mrs.
#'
#' @return A character vector of normalized names
#' @export
#'
#' @examples
#' normalize_names(c("  John Smith ", "JANE DOE", "Dr. Bob Wilson"))
normalize_names <- function(names, remove_titles = TRUE) {
  if (!is.character(names)) {
    stop("Input must be a character vector", call. = FALSE)
  }
  
  result <- names |>
    stringr::str_to_upper() |>
    stringr::str_squish() |>
    stringr::str_trim()
  
  if (remove_titles) {
    titles_pattern <- "^(DR\\.?|MR\\.?|MRS\\.?|MS\\.?|MISS)\\s+"
    result <- stringr::str_remove(result, titles_pattern)
  }
  
  result
}

#' Validate Date Formats
#'
#' Validates and standardizes date fields in health records, handling
#' multiple input formats and flagging invalid dates.
#'
#' @param dates A character or Date vector of dates
#' @param output_format The desired output format (default: "Y-m-d")
#' @param flag_future Logical, whether to flag future dates as invalid
#'
#' @return A list with 'valid_dates' and 'invalid_indices'
#' @export
#'
#' @examples
#' validate_dates(c("2023-01-15", "01/20/2023", "invalid", "2025-12-01"))
validate_dates <- function(dates, output_format = "%Y-%m-%d", flag_future = TRUE) {
  parsed <- lubridate::parse_date_time(
    dates,
    orders = c("ymd", "mdy", "dmy", "ymd HMS", "mdy HMS"),
    quiet = TRUE
  )
  
  invalid_idx <- which(is.na(parsed))
  future_idx <- integer(0)  # Initialize as empty vector
  
  if (flag_future) {
    future_idx <- which(parsed > Sys.Date())
    invalid_idx <- sort(unique(c(invalid_idx, future_idx)))
  }
  
  list(
    valid_dates = format(parsed, output_format),
    invalid_indices = invalid_idx,
    n_valid = sum(!is.na(parsed)) - length(future_idx),
    n_invalid = length(invalid_idx)
  )
}

#' Clean Health Records DataFrame
#'
#' Comprehensive cleaning pipeline for health records data including
#' name normalization, date validation, and removal of placeholder records.
#'
#' @param df A data frame containing health records
#' @param name_cols Character vector of column names containing patient names
#' @param date_cols Character vector of column names containing dates
#' @param remove_placeholders Logical, remove records with placeholder values
#'
#' @return A cleaned data frame with a 'cleaning_report' attribute
#' @export
#'
#' @examples
#' df <- data.frame(
#'   patient_name = c("John Doe", "UNKNOWN", "Jane Smith"),
#'   dob = c("1990-01-15", "1985-06-20", "invalid"),
#'   visit_date = c("2023-01-01", "2023-02-15", "2023-03-20")
#' )
#' clean_health_records(df, name_cols = "patient_name", date_cols = c("dob", "visit_date"))
clean_health_records <- function(df, 
                                  name_cols = NULL, 
                                  date_cols = NULL,
                                  remove_placeholders = TRUE) {
  if (!is.data.frame(df)) {
    stop("Input must be a data frame", call. = FALSE)
  }
  
  original_rows <- nrow(df)
  report <- list(original_rows = original_rows)
  
  # Normalize name columns
  if (!is.null(name_cols)) {
    for (col in name_cols) {
      if (col %in% names(df)) {
        df[[col]] <- normalize_names(df[[col]])
      }
    }
  }
  
  # Remove placeholder records
  if (remove_placeholders) {
    placeholder_patterns <- c("UNKNOWN", "N/A", "NA", "NULL", "NONE", "TEST", 
                              "SAMPLE", "DUMMY", "XXX", "000-00-0000")
    
    placeholder_mask <- rep(FALSE, nrow(df))
    
    for (col in names(df)) {
      if (is.character(df[[col]])) {
        col_upper <- toupper(df[[col]])
        placeholder_mask <- placeholder_mask | (col_upper %in% placeholder_patterns)
      }
    }
    
    df <- df[!placeholder_mask, ]
    report$placeholders_removed <- sum(placeholder_mask)
  }
  
  # Validate date columns
  if (!is.null(date_cols)) {
    date_issues <- list()
    for (col in date_cols) {
      if (col %in% names(df)) {
        validation <- validate_dates(df[[col]])
        df[[col]] <- validation$valid_dates
        date_issues[[col]] <- validation$n_invalid
      }
    }
    report$date_issues <- date_issues
  }
  
  report$final_rows <- nrow(df)
  report$rows_removed <- original_rows - nrow(df)
  
  attr(df, "cleaning_report") <- report
  df
}

#' Calculate Age from Date of Birth
#'
#' Calculates age in years from date of birth, with options for
#' reference date and age categorization.
#'
#' @param dob Date of birth (Date or character in Y-m-d format)
#' @param ref_date Reference date for age calculation (default: today)
#' @param categorize Logical, whether to return age categories
#'
#' @return Numeric vector of ages, or factor of age categories if categorize=TRUE
#' @export
#'
#' @examples
#' calculate_age(c("1990-01-15", "1985-06-20", "2000-12-01"))
#' calculate_age(c("1990-01-15", "1985-06-20"), categorize = TRUE)
calculate_age <- function(dob, ref_date = Sys.Date(), categorize = FALSE) {
  dob <- lubridate::as_date(dob)
  ref_date <- lubridate::as_date(ref_date)
  
  age <- as.numeric(difftime(ref_date, dob, units = "days")) / 365.25
  age <- floor(age)
  
  # Handle negative ages (future DOB)
  age[age < 0] <- NA
  
  if (categorize) {
    age_categories <- cut(
      age,
      breaks = c(-Inf, 0, 2, 12, 18, 35, 50, 65, 80, Inf),
      labels = c("Newborn", "Infant", "Child", "Adolescent", 
                 "Young Adult", "Adult", "Middle Age", "Senior", "Elderly"),
      right = FALSE
    )
    return(age_categories)
  }
  
  age
}