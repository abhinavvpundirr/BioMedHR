
options(shiny.maxRequestSize = 100 * 1024^2)

# Load required packages
library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(tidyr)
library(plotly)
library(DT)
library(lubridate)
library(stringr)

#' Normalize Patient Names
normalize_names <- function(names, remove_titles = TRUE) {
  if (!is.character(names)) {
    stop("Input must be a character vector", call. = FALSE)
  }
  
  result <- names |>
    str_to_upper() |>
    str_squish() |>
    str_trim()
  
  if (remove_titles) {
    titles_pattern <- "^(DR\\.?|MR\\.?|MRS\\.?|MS\\.?|MISS)\\s+"
    result <- str_remove(result, titles_pattern)
  }
  
  result
}

#' Calculate Age from Date of Birth
calculate_age <- function(dob, ref_date = Sys.Date(), categorize = FALSE) {
  dob <- as_date(dob)
  ref_date <- as_date(ref_date)
  
  age <- as.numeric(difftime(ref_date, dob, units = "days")) / 365.25
  age <- floor(age)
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

#' Detect Outliers
detect_outliers <- function(x, method = "iqr", threshold = NULL) {
  if (!is.numeric(x)) {
    stop("Input must be numeric", call. = FALSE)
  }
  
  x_clean <- x[!is.na(x)]
  
  if (method == "iqr") {
    threshold <- if(is.null(threshold)) 1.5 else threshold
    q1 <- quantile(x_clean, 0.25)
    q3 <- quantile(x_clean, 0.75)
    iqr <- q3 - q1
    lower <- q1 - threshold * iqr
    upper <- q3 + threshold * iqr
    outlier_idx <- which(x < lower | x > upper)
  } else if (method == "zscore") {
    threshold <- if(is.null(threshold)) 3 else threshold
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
    lower_bound = as.numeric(lower),
    upper_bound = as.numeric(upper),
    method = method,
    threshold = threshold
  )
}

#' Generate Synthetic Health Records Data
generate_synthetic_data <- function(n = 1000, seed = 42) {
  set.seed(seed)
  
  first_names <- c("John", "Jane", "Michael", "Emily", "David", "Sarah", 
                   "Robert", "Lisa", "William", "Jennifer", "James", "Maria",
                   "Carlos", "Wei", "Priya", "Ahmed", "Yuki", "Olga")
  last_names <- c("Smith", "Johnson", "Williams", "Brown", "Jones", "Garcia",
                  "Miller", "Davis", "Rodriguez", "Martinez", "Chen", "Kumar",
                  "Patel", "Kim", "Nguyen", "Ivanova", "Mueller", "Tanaka")
  
  dob <- Sys.Date() - years(sample(18:85, n, replace = TRUE)) -
    days(sample(0:364, n, replace = TRUE))
  
  visit_date <- Sys.Date() - days(sample(0:1825, n, replace = TRUE))
  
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


ui <- dashboardPage(
  skin = "blue",
  
  # Header
  dashboardHeader(
    title = "BioMedHR Dashboard",
    titleWidth = 280
  ),
  
  # Sidebar
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "sidebar",
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("Data Upload", tabName = "upload", icon = icon("upload")),
      menuItem("Data Cleaning", tabName = "cleaning", icon = icon("broom")),
      menuItem("Demographics", tabName = "demographics", icon = icon("users")),
      menuItem("Clinical Analysis", tabName = "analysis", icon = icon("chart-line")),
      menuItem("Outlier Detection", tabName = "outliers", icon = icon("exclamation-triangle")),
      menuItem("Export Data", tabName = "export", icon = icon("download"))
    ),
    hr(),
    div(style = "padding: 15px; color: #888;",
        h5("BioMedHR v0.1.0"),
        p("Biomedical Health Records Analysis Toolkit", style = "font-size: 11px;"),
        p("Created by Abhinav Pundir", style = "font-size: 11px;"),
        tags$a(href = "https://github.com/abhinavvpundirr/BioMedHR", 
               "View on GitHub", target = "_blank", style = "font-size: 11px;")
    )
  ),
  
  # Body
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper { background-color: #f4f6f9; }
        .box { border-top: 3px solid #3c8dbc; }
        .info-box { min-height: 90px; }
        .small-box { border-radius: 5px; }
        .nav-tabs-custom > .tab-content { padding: 15px; }
      "))
    ),
    
    tabItems(
      tabItem(
        tabName = "overview",
        fluidRow(
          infoBoxOutput("total_records", width = 3),
          infoBoxOutput("unique_patients", width = 3),
          infoBoxOutput("avg_age", width = 3),
          infoBoxOutput("date_range", width = 3)
        ),
        fluidRow(
          box(
            title = "Age Distribution", status = "primary", solidHeader = TRUE,
            width = 6, height = 420,
            plotlyOutput("overview_age_plot", height = "350px")
          ),
          box(
            title = "Gender Distribution", status = "primary", solidHeader = TRUE,
            width = 6, height = 420,
            plotlyOutput("overview_gender_plot", height = "350px")
          )
        ),
        fluidRow(
          box(
            title = "Patient Visits Over Time", status = "info", solidHeader = TRUE,
            width = 12, height = 380,
            plotlyOutput("overview_timeline", height = "300px")
          )
        )
      ),
      
      tabItem(
        tabName = "upload",
        fluidRow(
          box(
            title = "Upload Your Data", status = "primary", solidHeader = TRUE,
            width = 5,
            fileInput("file_upload", "Choose CSV File",
                      accept = c("text/csv", ".csv")),
            checkboxInput("header", "File has header row", TRUE),
            selectInput("separator", "Field Separator",
                        choices = c("Comma" = ",", "Semicolon" = ";", "Tab" = "\t")),
            hr(),
            h4("Or use sample data:"),
            actionButton("use_sample", "Load Sample Data (500 patients)", 
                         class = "btn-success btn-lg", icon = icon("database"),
                         style = "width: 100%;"),
            hr(),
            verbatimTextOutput("upload_status")
          ),
          box(
            title = "Map Your Columns", status = "warning", solidHeader = TRUE,
            width = 7,
            p("Tell us which columns contain which data:"),
            uiOutput("column_mapping_ui"),
            hr(),
            actionButton("apply_mapping", "Apply Column Mapping", 
                         class = "btn-primary", icon = icon("check"))
          )
        ),
        fluidRow(
          box(
            title = "Data Preview", status = "info", solidHeader = TRUE,
            width = 12, collapsible = TRUE,
            DT::dataTableOutput("data_preview")
          )
        )
      ),
      
      tabItem(
        tabName = "cleaning",
        fluidRow(
          box(
            title = "Cleaning Options", status = "primary", solidHeader = TRUE,
            width = 4,
            h4("Select cleaning operations:"),
            checkboxInput("clean_names", "Normalize Names (uppercase, trim spaces)", TRUE),
            checkboxInput("remove_placeholders", "Remove Placeholder Records (UNKNOWN, N/A, TEST)", TRUE),
            checkboxInput("remove_duplicates", "Remove Duplicate Records", FALSE),
            hr(),
            actionButton("run_cleaning", "Run Cleaning Pipeline", 
                         class = "btn-primary btn-lg", icon = icon("play"),
                         style = "width: 100%;"),
            br(), br(),
            actionButton("reset_data", "Reset to Original Data", 
                         class = "btn-warning", icon = icon("undo"),
                         style = "width: 100%;")
          ),
          box(
            title = "Cleaning Results", status = "success", solidHeader = TRUE,
            width = 8,
            fluidRow(
              valueBoxOutput("original_rows", width = 4),
              valueBoxOutput("cleaned_rows", width = 4),
              valueBoxOutput("removed_rows", width = 4)
            ),
            hr(),
            h4("Cleaning Report:"),
            verbatimTextOutput("cleaning_report")
          )
        ),
        fluidRow(
          box(
            title = "Cleaned Data Preview", status = "info", solidHeader = TRUE,
            width = 12,
            DT::dataTableOutput("cleaned_data_preview")
          )
        )
      ),
      
      tabItem(
        tabName = "demographics",
        fluidRow(
          box(
            title = "Age Distribution", status = "primary", solidHeader = TRUE,
            width = 6, height = 480,
            plotlyOutput("demo_age_hist", height = "400px")
          ),
          box(
            title = "Age Statistics", status = "info", solidHeader = TRUE,
            width = 6, height = 480,
            tableOutput("age_stats_table"),
            hr(),
            plotlyOutput("demo_age_box", height = "200px")
          )
        ),
        fluidRow(
          box(
            title = "Gender Breakdown", status = "primary", solidHeader = TRUE,
            width = 4, height = 400,
            plotlyOutput("demo_gender_pie", height = "320px")
          ),
          box(
            title = "Age by Gender", status = "primary", solidHeader = TRUE,
            width = 4, height = 400,
            plotlyOutput("demo_age_gender", height = "320px")
          ),
          box(
            title = "Age Categories", status = "primary", solidHeader = TRUE,
            width = 4, height = 400,
            plotlyOutput("demo_age_categories", height = "320px")
          )
        )
      ),
      
      tabItem(
        tabName = "analysis",
        fluidRow(
          box(
            title = "Select Variables", status = "primary", solidHeader = TRUE,
            width = 3,
            uiOutput("analysis_var_select"),
            hr(),
            radioButtons("analysis_type", "Analysis Type:",
                         choices = c("Correlation Matrix" = "correlation",
                                     "Distribution Comparison" = "distribution",
                                     "Summary Statistics" = "summary")),
            hr(),
            actionButton("run_analysis", "Run Analysis",
                         class = "btn-primary", icon = icon("calculator"),
                         style = "width: 100%;")
          ),
          box(
            title = "Analysis Results", status = "success", solidHeader = TRUE,
            width = 9,
            plotlyOutput("analysis_plot", height = "450px")
          )
        ),
        fluidRow(
          box(
            title = "Detailed Statistics", status = "info", solidHeader = TRUE,
            width = 12,
            DT::dataTableOutput("analysis_table")
          )
        )
      ),
      
      tabItem(
        tabName = "outliers",
        fluidRow(
          box(
            title = "Outlier Detection Settings", status = "primary", solidHeader = TRUE,
            width = 4,
            uiOutput("outlier_var_select"),
            radioButtons("outlier_method", "Detection Method:",
                         choices = c("IQR Method (recommended)" = "iqr", 
                                     "Z-Score Method" = "zscore")),
            sliderInput("outlier_threshold", "Sensitivity Threshold:",
                        min = 1, max = 5, value = 1.5, step = 0.1),
            helpText("Lower = more outliers detected. IQR default: 1.5, Z-score default: 3"),
            hr(),
            actionButton("detect_outliers_btn", "Detect Outliers", 
                         class = "btn-primary btn-lg", icon = icon("search"),
                         style = "width: 100%;")
          ),
          box(
            title = "Outlier Summary", status = "warning", solidHeader = TRUE,
            width = 8,
            fluidRow(
              valueBoxOutput("n_outliers", width = 4),
              valueBoxOutput("outlier_pct", width = 4),
              valueBoxOutput("outlier_range", width = 4)
            ),
            plotlyOutput("outlier_plot", height = "280px")
          )
        ),
        fluidRow(
          box(
            title = "Outlier Records", status = "danger", solidHeader = TRUE,
            width = 12,
            DT::dataTableOutput("outlier_table")
          )
        )
      ),
      
      tabItem(
        tabName = "export",
        fluidRow(
          box(
            title = "Export Options", status = "primary", solidHeader = TRUE,
            width = 6,
            radioButtons("export_data_type", "Data to Export:",
                         choices = c("Cleaned Data" = "cleaned",
                                     "Original Data" = "original",
                                     "Outliers Only" = "outliers")),
            hr(),
            radioButtons("export_format", "File Format:",
                         choices = c("CSV" = "csv", "Tab-separated (TSV)" = "tsv")),
            hr(),
            downloadButton("download_data", "Download Data", 
                           class = "btn-success btn-lg", style = "width: 100%;"),
            br(), br(),
            downloadButton("download_report", "Download Analysis Report", 
                           class = "btn-info btn-lg", style = "width: 100%;")
          ),
          box(
            title = "Export Preview", status = "info", solidHeader = TRUE,
            width = 6,
            h4("What you're downloading:"),
            verbatimTextOutput("export_preview"),
            hr(),
            h4("Data Summary:"),
            tableOutput("export_summary")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive values to store data across the app
  rv <- reactiveValues(
    original_data = NULL,
    cleaned_data = NULL,
    cleaning_report = NULL,
    outliers = NULL,
    col_mapping = list(
      patient_id = NULL,
      name = NULL,
      dob = NULL,
      gender = NULL,
      visit_date = NULL
    )
  )
  
  # Handle file upload
  observeEvent(input$file_upload, {
    req(input$file_upload)
    
    tryCatch({
      rv$original_data <- read.csv(
        input$file_upload$datapath,
        header = input$header,
        sep = input$separator,
        stringsAsFactors = FALSE
      )
      rv$cleaned_data <- rv$original_data
      rv$cleaning_report <- NULL
      rv$outliers <- NULL
      
      showNotification("File uploaded successfully!", type = "message", duration = 3)
    }, error = function(e) {
      showNotification(paste("Error reading file:", e$message), type = "error")
    })
  })
  
  # Handle "Use Sample Data" button
  observeEvent(input$use_sample, {
    rv$original_data <- generate_synthetic_data(500)
    rv$cleaned_data <- rv$original_data
    rv$cleaning_report <- NULL
    rv$outliers <- NULL
    
    # Auto-set column mappings for sample data
    rv$col_mapping <- list(
      patient_id = "patient_id",
      name = "first_name",
      dob = "dob",
      gender = "gender",
      visit_date = "visit_date"
    )
    
    showNotification("Sample data loaded! 500 patient records ready.", 
                     type = "message", duration = 3)
  })
  
  # Upload status text
  output$upload_status <- renderPrint({
    if (is.null(rv$original_data)) {
      cat("No data loaded yet.\n")
      cat("Upload a CSV file or click 'Load Sample Data' to get started.")
    } else {
      cat(sprintf("✓ Data loaded successfully!\n"))
      cat(sprintf("  Rows: %d\n", nrow(rv$original_data)))
      cat(sprintf("  Columns: %d\n", ncol(rv$original_data)))
      cat(sprintf("\nColumn names:\n"))
      cat(paste(" ", names(rv$original_data), collapse = "\n"))
    }
  })
  
  # Column mapping UI
  output$column_mapping_ui <- renderUI({
    req(rv$original_data)
    cols <- c("(Auto-detect)" = "", names(rv$original_data))
    
    tagList(
      fluidRow(
        column(6, selectInput("map_patient_id", "Patient ID:", choices = cols, 
                              selected = rv$col_mapping$patient_id)),
        column(6, selectInput("map_name", "Name:", choices = cols,
                              selected = rv$col_mapping$name))
      ),
      fluidRow(
        column(6, selectInput("map_dob", "Date of Birth:", choices = cols,
                              selected = rv$col_mapping$dob)),
        column(6, selectInput("map_gender", "Gender:", choices = cols,
                              selected = rv$col_mapping$gender))
      ),
      fluidRow(
        column(6, selectInput("map_visit_date", "Visit Date:", choices = cols,
                              selected = rv$col_mapping$visit_date))
      )
    )
  })
  
  # Apply column mapping
  observeEvent(input$apply_mapping, {
    rv$col_mapping <- list(
      patient_id = if(input$map_patient_id != "") input$map_patient_id else NULL,
      name = if(input$map_name != "") input$map_name else NULL,
      dob = if(input$map_dob != "") input$map_dob else NULL,
      gender = if(input$map_gender != "") input$map_gender else NULL,
      visit_date = if(input$map_visit_date != "") input$map_visit_date else NULL
    )
    showNotification("Column mapping applied!", type = "message")
  })
  
  # Data preview table
  output$data_preview <- DT::renderDataTable({
    req(rv$original_data)
    DT::datatable(
      head(rv$original_data, 100),
      options = list(scrollX = TRUE, pageLength = 10),
      caption = "Showing first 100 rows"
    )
  })
  
  observeEvent(input$run_cleaning, {
    req(rv$original_data)
    
    df <- rv$original_data
    report <- list(original_rows = nrow(df), operations = c())
    
    # Normalize names
    if (input$clean_names && !is.null(rv$col_mapping$name)) {
      col <- rv$col_mapping$name
      if (col %in% names(df)) {
        df[[col]] <- normalize_names(df[[col]])
        report$operations <- c(report$operations, "Names normalized")
      }
    }
    
    # Remove placeholders
    if (input$remove_placeholders) {
      placeholder_patterns <- c("UNKNOWN", "N/A", "NA", "NULL", "NONE", "TEST", 
                                "SAMPLE", "DUMMY", "XXX", "000-00-0000", "")
      mask <- rep(FALSE, nrow(df))
      
      for (col in names(df)) {
        if (is.character(df[[col]])) {
          mask <- mask | (toupper(trimws(df[[col]])) %in% placeholder_patterns)
        }
      }
      
      removed_placeholders <- sum(mask)
      df <- df[!mask, ]
      report$placeholders_removed <- removed_placeholders
      report$operations <- c(report$operations, 
                             sprintf("Removed %d placeholder records", removed_placeholders))
    }
    
    # Remove duplicates
    if (input$remove_duplicates) {
      n_before <- nrow(df)
      df <- distinct(df)
      removed_dupes <- n_before - nrow(df)
      report$duplicates_removed <- removed_dupes
      report$operations <- c(report$operations,
                             sprintf("Removed %d duplicate records", removed_dupes))
    }
    
    report$final_rows <- nrow(df)
    report$rows_removed <- report$original_rows - report$final_rows
    
    rv$cleaned_data <- df
    rv$cleaning_report <- report
    
    showNotification(
      sprintf("Cleaning complete! Removed %d records.", report$rows_removed),
      type = "message", duration = 5
    )
  })
  
  # Reset data
  observeEvent(input$reset_data, {
    rv$cleaned_data <- rv$original_data
    rv$cleaning_report <- NULL
    showNotification("Data reset to original.", type = "warning")
  })
  
  # Cleaning report output
  output$cleaning_report <- renderPrint({
    if (is.null(rv$cleaning_report)) {
      cat("No cleaning performed yet.\n")
      cat("Select options and click 'Run Cleaning Pipeline'.")
    } else {
      report <- rv$cleaning_report
      cat("=== CLEANING REPORT ===\n\n")
      cat(sprintf("Original records: %d\n", report$original_rows))
      cat(sprintf("Final records: %d\n", report$final_rows))
      cat(sprintf("Total removed: %d (%.1f%%)\n\n", 
                  report$rows_removed,
                  100 * report$rows_removed / report$original_rows))
      cat("Operations performed:\n")
      for (op in report$operations) {
        cat(sprintf("  ✓ %s\n", op))
      }
    }
  })
  
  # Value boxes for cleaning
  output$original_rows <- renderValueBox({
    n <- if(is.null(rv$cleaning_report)) 
      ifelse(is.null(rv$original_data), 0, nrow(rv$original_data))
    else rv$cleaning_report$original_rows
    valueBox(format(n, big.mark = ","), "Original Rows", 
             icon = icon("database"), color = "blue")
  })
  
  output$cleaned_rows <- renderValueBox({
    n <- if(is.null(rv$cleaning_report)) 
      ifelse(is.null(rv$cleaned_data), 0, nrow(rv$cleaned_data))
    else rv$cleaning_report$final_rows
    valueBox(format(n, big.mark = ","), "Cleaned Rows", 
             icon = icon("check-circle"), color = "green")
  })
  
  output$removed_rows <- renderValueBox({
    n <- if(is.null(rv$cleaning_report)) 0 else rv$cleaning_report$rows_removed
    valueBox(format(n, big.mark = ","), "Rows Removed", 
             icon = icon("trash"), color = "red")
  })
  
  output$cleaned_data_preview <- DT::renderDataTable({
    req(rv$cleaned_data)
    DT::datatable(head(rv$cleaned_data, 100),
                  options = list(scrollX = TRUE, pageLength = 10))
  })
  
  output$total_records <- renderInfoBox({
    n <- if(is.null(rv$cleaned_data)) 0 else nrow(rv$cleaned_data)
    infoBox("Total Records", format(n, big.mark = ","), 
            icon = icon("database"), color = "blue", fill = TRUE)
  })
  
  output$unique_patients <- renderInfoBox({
    n <- 0
    if (!is.null(rv$cleaned_data) && !is.null(rv$col_mapping$patient_id)) {
      col <- rv$col_mapping$patient_id
      if (col %in% names(rv$cleaned_data)) {
        n <- length(unique(rv$cleaned_data[[col]]))
      }
    } else if (!is.null(rv$cleaned_data)) {
      n <- nrow(rv$cleaned_data)
    }
    infoBox("Unique Patients", format(n, big.mark = ","), 
            icon = icon("users"), color = "green", fill = TRUE)
  })
  
  output$avg_age <- renderInfoBox({
    avg <- "N/A"
    if (!is.null(rv$cleaned_data) && !is.null(rv$col_mapping$dob)) {
      col <- rv$col_mapping$dob
      if (col %in% names(rv$cleaned_data)) {
        ages <- calculate_age(rv$cleaned_data[[col]])
        avg <- sprintf("%.1f years", mean(ages, na.rm = TRUE))
      }
    }
    infoBox("Average Age", avg, icon = icon("birthday-cake"), 
            color = "yellow", fill = TRUE)
  })
  
  output$date_range <- renderInfoBox({
    range_txt <- "N/A"
    if (!is.null(rv$cleaned_data) && !is.null(rv$col_mapping$visit_date)) {
      col <- rv$col_mapping$visit_date
      if (col %in% names(rv$cleaned_data)) {
        dates <- as.Date(rv$cleaned_data[[col]])
        range_txt <- sprintf("%s to %s", 
                             format(min(dates, na.rm = TRUE), "%b %Y"),
                             format(max(dates, na.rm = TRUE), "%b %Y"))
      }
    }
    infoBox("Visit Date Range", range_txt, 
            icon = icon("calendar"), color = "purple", fill = TRUE)
  })
  
  output$overview_age_plot <- renderPlotly({
    req(rv$cleaned_data, rv$col_mapping$dob)
    
    col <- rv$col_mapping$dob
    req(col %in% names(rv$cleaned_data))
    
    ages <- calculate_age(rv$cleaned_data[[col]])
    df <- data.frame(age = ages[!is.na(ages)])
    
    p <- ggplot(df, aes(x = age)) +
      geom_histogram(bins = 25, fill = "#3498db", color = "white", alpha = 0.8) +
      geom_density(aes(y = after_stat(count)), color = "#e74c3c", linewidth = 1) +
      labs(x = "Age (years)", y = "Count") +
      theme_minimal() +
      theme(text = element_text(size = 12))
    
    ggplotly(p) |> layout(showlegend = FALSE)
  })
  
  output$overview_gender_plot <- renderPlotly({
    req(rv$cleaned_data, rv$col_mapping$gender)
    
    col <- rv$col_mapping$gender
    req(col %in% names(rv$cleaned_data))
    
    gender_df <- rv$cleaned_data |>
      count(.data[[col]]) |>
      mutate(percentage = round(n / sum(n) * 100, 1))
    
    colors <- c("M" = "#3498db", "F" = "#e74c3c", "Male" = "#3498db", "Female" = "#e74c3c")
    
    p <- ggplot(gender_df, aes(x = .data[[col]], y = n, fill = .data[[col]])) +
      geom_col(width = 0.6) +
      geom_text(aes(label = sprintf("%d\n(%.1f%%)", n, percentage)), 
                vjust = -0.3, size = 4) +
      scale_fill_manual(values = colors) +
      labs(x = "Gender", y = "Count") +
      theme_minimal() +
      theme(legend.position = "none") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.2)))
    
    ggplotly(p) |> layout(showlegend = FALSE)
  })
  
  output$overview_timeline <- renderPlotly({
    req(rv$cleaned_data, rv$col_mapping$visit_date)
    
    col <- rv$col_mapping$visit_date
    req(col %in% names(rv$cleaned_data))
    
    timeline_df <- rv$cleaned_data |>
      mutate(month = floor_date(as.Date(.data[[col]]), "month")) |>
      count(month) |>
      arrange(month)
    
    p <- ggplot(timeline_df, aes(x = month, y = n)) +
      geom_area(fill = "#3498db", alpha = 0.3) +
      geom_line(color = "#3498db", linewidth = 1) +
      geom_point(color = "#3498db", size = 2) +
      labs(x = "Month", y = "Number of Visits") +
      theme_minimal() +
      scale_x_date(date_labels = "%b %Y", date_breaks = "3 months") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  output$demo_age_hist <- renderPlotly({
    req(rv$cleaned_data, rv$col_mapping$dob)
    
    ages <- calculate_age(rv$cleaned_data[[rv$col_mapping$dob]])
    df <- data.frame(age = ages[!is.na(ages)])
    
    p <- ggplot(df, aes(x = age)) +
      geom_histogram(aes(y = after_stat(density)), bins = 30, 
                     fill = "#3498db", color = "white", alpha = 0.7) +
      geom_density(color = "#e74c3c", linewidth = 1.2) +
      labs(x = "Age (years)", y = "Density") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$age_stats_table <- renderTable({
    req(rv$cleaned_data, rv$col_mapping$dob)
    
    ages <- calculate_age(rv$cleaned_data[[rv$col_mapping$dob]])
    ages <- ages[!is.na(ages)]
    
    data.frame(
      Statistic = c("Count", "Mean", "Median", "Std Dev", "Min", "Max", "25th %ile", "75th %ile"),
      Value = c(
        format(length(ages), big.mark = ","),
        sprintf("%.1f years", mean(ages)),
        sprintf("%.1f years", median(ages)),
        sprintf("%.1f", sd(ages)),
        sprintf("%d years", min(ages)),
        sprintf("%d years", max(ages)),
        sprintf("%.1f years", quantile(ages, 0.25)),
        sprintf("%.1f years", quantile(ages, 0.75))
      )
    )
  }, striped = TRUE, hover = TRUE, width = "100%")
  
  output$demo_age_box <- renderPlotly({
    req(rv$cleaned_data, rv$col_mapping$dob)
    
    ages <- calculate_age(rv$cleaned_data[[rv$col_mapping$dob]])
    df <- data.frame(age = ages[!is.na(ages)])
    
    p <- ggplot(df, aes(y = age)) +
      geom_boxplot(fill = "#3498db", alpha = 0.7, width = 0.5) +
      coord_flip() +
      labs(y = "Age (years)") +
      theme_minimal() +
      theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
    
    ggplotly(p)
  })
  
  output$demo_gender_pie <- renderPlotly({
    req(rv$cleaned_data, rv$col_mapping$gender)
    
    gender_df <- rv$cleaned_data |>
      count(.data[[rv$col_mapping$gender]])
    
    plot_ly(gender_df, labels = ~get(rv$col_mapping$gender), values = ~n, 
            type = "pie",
            marker = list(colors = c("#3498db", "#e74c3c", "#2ecc71")),
            textinfo = "label+percent") |>
      layout(showlegend = TRUE)
  })
  
  output$demo_age_gender <- renderPlotly({
    req(rv$cleaned_data, rv$col_mapping$dob, rv$col_mapping$gender)
    
    df <- rv$cleaned_data |>
      mutate(age = calculate_age(.data[[rv$col_mapping$dob]]))
    
    p <- ggplot(df, aes(x = .data[[rv$col_mapping$gender]], y = age, 
                        fill = .data[[rv$col_mapping$gender]])) +
      geom_violin(alpha = 0.7) +
      geom_boxplot(width = 0.15, fill = "white", alpha = 0.8) +
      scale_fill_manual(values = c("M" = "#3498db", "F" = "#e74c3c",
                                   "Male" = "#3498db", "Female" = "#e74c3c")) +
      labs(x = "Gender", y = "Age (years)") +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p)
  })
  
  output$demo_age_categories <- renderPlotly({
    req(rv$cleaned_data, rv$col_mapping$dob)
    
    df <- rv$cleaned_data |>
      mutate(age_cat = calculate_age(.data[[rv$col_mapping$dob]], categorize = TRUE)) |>
      count(age_cat) |>
      filter(!is.na(age_cat))
    
    p <- ggplot(df, aes(x = age_cat, y = n, fill = age_cat)) +
      geom_col() +
      scale_fill_viridis_d() +
      labs(x = "Age Category", y = "Count") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  
  
  output$analysis_var_select <- renderUI({
    req(rv$cleaned_data)
    numeric_cols <- names(rv$cleaned_data)[sapply(rv$cleaned_data, is.numeric)]
    
    checkboxGroupInput("analysis_vars", "Select numeric variables:",
                       choices = numeric_cols, selected = numeric_cols[1:min(4, length(numeric_cols))])
  })
  
  output$analysis_plot <- renderPlotly({
    req(rv$cleaned_data, input$analysis_vars)
    req(length(input$analysis_vars) >= 1)
    
    if (input$analysis_type == "correlation" && length(input$analysis_vars) >= 2) {
      cor_matrix <- cor(rv$cleaned_data[input$analysis_vars], use = "pairwise.complete.obs")
      
      plot_ly(z = cor_matrix, x = colnames(cor_matrix), y = rownames(cor_matrix),
              type = "heatmap", colorscale = "RdBu", zmin = -1, zmax = 1) |>
        layout(title = "Correlation Matrix")
      
    } else if (input$analysis_type == "distribution") {
      df_long <- rv$cleaned_data |>
        select(all_of(input$analysis_vars)) |>
        pivot_longer(everything(), names_to = "variable", values_to = "value")
      
      p <- ggplot(df_long, aes(x = value, fill = variable)) +
        geom_histogram(alpha = 0.6, position = "identity", bins = 30) +
        facet_wrap(~variable, scales = "free") +
        theme_minimal() +
        theme(legend.position = "none")
      
      ggplotly(p)
      
    } else {
      df_long <- rv$cleaned_data |>
        select(all_of(input$analysis_vars)) |>
        pivot_longer(everything(), names_to = "variable", values_to = "value")
      
      p <- ggplot(df_long, aes(x = variable, y = value, fill = variable)) +
        geom_boxplot(alpha = 0.7) +
        theme_minimal() +
        theme(legend.position = "none",
              axis.text.x = element_text(angle = 45, hjust = 1))
      
      ggplotly(p)
    }
  })
  
  output$analysis_table <- DT::renderDataTable({
    req(rv$cleaned_data, input$analysis_vars)
    
    summary_df <- purrr::map_dfr(input$analysis_vars, function(var) {
      values <- rv$cleaned_data[[var]]
      data.frame(
        Variable = var,
        N = sum(!is.na(values)),
        Mean = round(mean(values, na.rm = TRUE), 2),
        SD = round(sd(values, na.rm = TRUE), 2),
        Median = round(median(values, na.rm = TRUE), 2),
        Min = round(min(values, na.rm = TRUE), 2),
        Max = round(max(values, na.rm = TRUE), 2)
      )
    })
    
    DT::datatable(summary_df, options = list(dom = 't', pageLength = 20))
  })
  
  
  output$outlier_var_select <- renderUI({
    req(rv$cleaned_data)
    numeric_cols <- names(rv$cleaned_data)[sapply(rv$cleaned_data, is.numeric)]
    selectInput("outlier_var", "Select variable to check:", choices = numeric_cols)
  })
  
  observeEvent(input$detect_outliers_btn, {
    req(rv$cleaned_data, input$outlier_var)
    
    values <- rv$cleaned_data[[input$outlier_var]]
    rv$outliers <- detect_outliers(values, method = input$outlier_method, 
                                   threshold = input$outlier_threshold)
    
    showNotification(
      sprintf("Found %d outliers in %s", rv$outliers$n_outliers, input$outlier_var),
      type = if(rv$outliers$n_outliers > 0) "warning" else "message"
    )
  })
  
  output$n_outliers <- renderValueBox({
    n <- if(is.null(rv$outliers)) 0 else rv$outliers$n_outliers
    valueBox(n, "Outliers Found", icon = icon("exclamation-triangle"), color = "red")
  })
  
  output$outlier_pct <- renderValueBox({
    pct <- "0%"
    if (!is.null(rv$outliers) && !is.null(rv$cleaned_data)) {
      pct <- sprintf("%.1f%%", 100 * rv$outliers$n_outliers / nrow(rv$cleaned_data))
    }
    valueBox(pct, "of Total", icon = icon("percent"), color = "yellow")
  })
  
  output$outlier_range <- renderValueBox({
    range_txt <- "N/A"
    if (!is.null(rv$outliers)) {
      range_txt <- sprintf("%.1f - %.1f", rv$outliers$lower_bound, rv$outliers$upper_bound)
    }
    valueBox(range_txt, "Normal Range", icon = icon("arrows-alt-h"), color = "green")
  })
  
  output$outlier_plot <- renderPlotly({
    req(rv$cleaned_data, input$outlier_var, rv$outliers)
    
    df <- data.frame(
      index = seq_len(nrow(rv$cleaned_data)),
      value = rv$cleaned_data[[input$outlier_var]],
      outlier = seq_len(nrow(rv$cleaned_data)) %in% rv$outliers$outlier_indices
    )
    
    p <- ggplot(df, aes(x = index, y = value, color = outlier)) +
      geom_point(alpha = 0.6, size = 1.5) +
      geom_hline(yintercept = rv$outliers$lower_bound, linetype = "dashed", color = "red") +
      geom_hline(yintercept = rv$outliers$upper_bound, linetype = "dashed", color = "red") +
      scale_color_manual(values = c("FALSE" = "#3498db", "TRUE" = "#e74c3c"),
                         labels = c("Normal", "Outlier")) +
      labs(x = "Record Index", y = input$outlier_var, color = "") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$outlier_table <- DT::renderDataTable({
    req(rv$cleaned_data, rv$outliers)
    
    if (length(rv$outliers$outlier_indices) > 0) {
      DT::datatable(
        rv$cleaned_data[rv$outliers$outlier_indices, ],
        options = list(scrollX = TRUE, pageLength = 10),
        caption = sprintf("Showing %d outlier records", rv$outliers$n_outliers)
      )
    } else {
      DT::datatable(data.frame(Message = "No outliers detected"))
    }
  })
  
  output$export_preview <- renderPrint({
    if (is.null(rv$cleaned_data)) {
      cat("No data to export. Please load data first.")
    } else {
      data_type <- switch(input$export_data_type,
                          "cleaned" = "Cleaned",
                          "original" = "Original",
                          "outliers" = "Outliers Only")
      
      n_rows <- switch(input$export_data_type,
                       "cleaned" = nrow(rv$cleaned_data),
                       "original" = nrow(rv$original_data),
                       "outliers" = if(!is.null(rv$outliers)) rv$outliers$n_outliers else 0)
      
      cat(sprintf("Export Type: %s Data\n", data_type))
      cat(sprintf("Format: %s\n", toupper(input$export_format)))
      cat(sprintf("Rows: %s\n", format(n_rows, big.mark = ",")))
      cat(sprintf("Columns: %d\n", ncol(rv$cleaned_data)))
    }
  })
  
  output$export_summary <- renderTable({
    req(rv$cleaned_data)
    
    data.frame(
      Metric = c("Total Records", "Columns", "Numeric Variables", "Text Variables"),
      Value = c(
        format(nrow(rv$cleaned_data), big.mark = ","),
        ncol(rv$cleaned_data),
        sum(sapply(rv$cleaned_data, is.numeric)),
        sum(sapply(rv$cleaned_data, is.character))
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$download_data <- downloadHandler(
    filename = function() {
      ext <- if(input$export_format == "csv") "csv" else "tsv"
      sprintf("biomedhr_export_%s.%s", format(Sys.Date(), "%Y%m%d"), ext)
    },
    content = function(file) {
      data_to_export <- switch(input$export_data_type,
                               "cleaned" = rv$cleaned_data,
                               "original" = rv$original_data,
                               "outliers" = if(!is.null(rv$outliers)) 
                                 rv$cleaned_data[rv$outliers$outlier_indices, ] 
                               else rv$cleaned_data)
      
      sep <- if(input$export_format == "csv") "," else "\t"
      write.table(data_to_export, file, sep = sep, row.names = FALSE, quote = TRUE)
    }
  )
  
  output$download_report <- downloadHandler(
    filename = function() {
      sprintf("biomedhr_report_%s.txt", format(Sys.Date(), "%Y%m%d"))
    },
    content = function(file) {
      lines <- c(
        "========================================",
        "BioMedHR Analysis Report",
        sprintf("Generated: %s", Sys.time()),
        "========================================",
        "",
        "DATA SUMMARY",
        "------------",
        sprintf("Total Records: %s", format(nrow(rv$cleaned_data), big.mark = ",")),
        sprintf("Total Columns: %d", ncol(rv$cleaned_data)),
        ""
      )
      
      if (!is.null(rv$cleaning_report)) {
        lines <- c(lines,
                   "CLEANING REPORT",
                   "---------------",
                   sprintf("Original rows: %d", rv$cleaning_report$original_rows),
                   sprintf("Final rows: %d", rv$cleaning_report$final_rows),
                   sprintf("Rows removed: %d", rv$cleaning_report$rows_removed),
                   "")
      }
      
      if (!is.null(rv$outliers)) {
        lines <- c(lines,
                   "OUTLIER DETECTION",
                   "-----------------",
                   sprintf("Variable: %s", input$outlier_var),
                   sprintf("Method: %s", rv$outliers$method),
                   sprintf("Outliers found: %d", rv$outliers$n_outliers),
                   sprintf("Normal range: %.2f to %.2f", 
                           rv$outliers$lower_bound, rv$outliers$upper_bound),
                   "")
      }
      
      writeLines(lines, file)
    }
  )
}


shinyApp(ui = ui, server = server)