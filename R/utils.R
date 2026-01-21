#' Null-coalescing Operator
#'
#' Returns the left side if not NULL, otherwise the right side.
#'
#' @param x Left operand
#' @param y Right operand (default value)
#'
#' @return x if not NULL, otherwise y
#' @keywords internal
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

#' Generate Synthetic Health Records Data
#'
#' Creates synthetic health records data for testing and demonstration.
#'
#' @param n Number of records to generate
#' @param seed Random seed for reproducibility
#'
#' @return A data frame with synthetic patient records
#' @export
#'
#' @examples
#' synthetic_data <- generate_synthetic_data(100)
generate_synthetic_data <- function(n = 1000, seed = 42) {
  set.seed(seed)
  
  first_names <- c("John", "Jane", "Michael", "Emily", "David", "Sarah", 
                   "Robert", "Lisa", "William", "Jennifer", "James", "Maria",
                   "Carlos", "Wei", "Priya", "Ahmed", "Yuki", "Olga")
  last_names <- c("Smith", "Johnson", "Williams", "Brown", "Jones", "Garcia",
                  "Miller", "Davis", "Rodriguez", "Martinez", "Chen", "Kumar",
                  "Patel", "Kim", "Nguyen", "Ivanova", "Mueller", "Tanaka")
  
  # Generate dates of birth (ages 0-100)
  dob <- Sys.Date() - lubridate::years(sample(0:100, n, replace = TRUE)) -
    lubridate::days(sample(0:364, n, replace = TRUE))
  
  # Generate visit dates (within last 5 years)
  visit_date <- Sys.Date() - lubridate::days(sample(0:1825, n, replace = TRUE))
  
  data.frame(
    patient_id = sprintf("P%06d", 1:n),
    first_name = sample(first_names, n, replace = TRUE),
    last_name = sample(last_names, n, replace = TRUE),
    dob = as.character(dob),
    gender = sample(c("M", "F"), n, replace = TRUE, prob = c(0.48, 0.52)),
    visit_date = as.character(visit_date),
    systolic_bp = round(rnorm(n, mean = 120, sd = 15)),
    diastolic_bp = round(rnorm(n, mean = 80, sd = 10)),
    heart_rate = round(rnorm(n, mean = 72, sd = 12)),
    bmi = round(rnorm(n, mean = 26, sd = 5), 1),
    cholesterol = round(rnorm(n, mean = 200, sd = 40)),
    glucose = round(rnorm(n, mean = 100, sd = 25)),
    diagnosis_code = sample(c("E11", "I10", "J06", "M54", "F32", "K21"), n, replace = TRUE),
    stringsAsFactors = FALSE
  )
}