#' Create Age Distribution Plot
#'
#' Generates a publication-ready histogram of age distribution with
#' optional density overlay and summary statistics annotation.
#'
#' @param ages Numeric vector of ages
#' @param title Plot title
#' @param bins Number of histogram bins
#' @param show_density Logical, whether to overlay density curve
#' @param show_stats Logical, whether to annotate with summary statistics
#' @param fill_color Fill color for histogram bars
#'
#' @return A ggplot2 object
#' @export
#'
#' @examples
#' plot_age_distribution(c(25, 34, 45, 67, 23, 56, 78, 34, 45, 56))
plot_age_distribution <- function(ages, 
                                   title = "Age Distribution",
                                   bins = 30,
                                   show_density = TRUE,
                                   show_stats = TRUE,
                                   fill_color = "#3498db") {
  
  df <- data.frame(age = ages)
  
  p <- ggplot2::ggplot(df, ggplot2::aes(x = age)) +
    ggplot2::geom_histogram(
      ggplot2::aes(y = ggplot2::after_stat(density)),
      bins = bins,
      fill = fill_color,
      color = "white",
      alpha = 0.7
    ) +
    ggplot2::labs(
      title = title,
      x = "Age (years)",
      y = "Density"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, size = 14, face = "bold"),
      axis.title = ggplot2::element_text(size = 12),
      panel.grid.minor = ggplot2::element_blank()
    )
  
  if (show_density) {
    p <- p + ggplot2::geom_density(
      color = "#e74c3c",
      linewidth = 1.2
    )
  }
  
  if (show_stats) {
    stats_text <- sprintf(
      "n = %d\nMean = %.1f\nMedian = %.1f\nSD = %.1f",
      length(ages),
      mean(ages, na.rm = TRUE),
      median(ages, na.rm = TRUE),
      sd(ages, na.rm = TRUE)
    )
    
    p <- p + ggplot2::annotate(
      "text",
      x = max(ages, na.rm = TRUE) * 0.85,
      y = Inf,
      label = stats_text,
      hjust = 0,
      vjust = 1.5,
      size = 3.5,
      fontface = "italic"
    )
  }
  
  p
}

#' Create Gender Distribution Plot
#'
#' Generates a bar chart showing gender distribution with percentages.
#'
#' @param genders Character vector of gender values
#' @param title Plot title
#' @param colors Named vector of colors for each gender category
#'
#' @return A ggplot2 object
#' @export
plot_gender_distribution <- function(genders, 
                                      title = "Gender Distribution",
                                      colors = NULL) {
  
  df <- data.frame(gender = genders) |>
    dplyr::count(gender) |>
    dplyr::mutate(
      percentage = n / sum(n) * 100,
      label = sprintf("%d (%.1f%%)", n, percentage)
    )
  
  if (is.null(colors)) {
    colors <- c("M" = "#3498db", "F" = "#e74c3c", "Male" = "#3498db", 
                "Female" = "#e74c3c", "Other" = "#2ecc71", "Unknown" = "#95a5a6")
  }
  
  ggplot2::ggplot(df, ggplot2::aes(x = gender, y = n, fill = gender)) +
    ggplot2::geom_col(width = 0.6, show.legend = FALSE) +
    ggplot2::geom_text(
      ggplot2::aes(label = label),
      vjust = -0.5,
      size = 4
    ) +
    ggplot2::scale_fill_manual(values = colors) +
    ggplot2::labs(
      title = title,
      x = "Gender",
      y = "Count"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, size = 14, face = "bold"),
      axis.title = ggplot2::element_text(size = 12),
      panel.grid.major.x = ggplot2::element_blank()
    ) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.15)))
}

#' Create Correlation Heatmap
#'
#' Generates a correlation heatmap for numeric variables in a data frame.
#'
#' @param df A data frame
#' @param numeric_vars Character vector of numeric variable names (NULL = all numeric)
#' @param method Correlation method: "pearson", "spearman", or "kendall"
#' @param title Plot title
#'
#' @return A ggplot2 object
#' @export
plot_correlation_heatmap <- function(df, 
                                      numeric_vars = NULL,
                                      method = "pearson",
                                      title = "Correlation Heatmap") {
  
  if (is.null(numeric_vars)) {
    numeric_vars <- names(df)[sapply(df, is.numeric)]
  }
  
  cor_matrix <- cor(df[numeric_vars], use = "pairwise.complete.obs", method = method)
  
  # Convert to long format
  cor_df <- as.data.frame(as.table(cor_matrix))
  names(cor_df) <- c("Var1", "Var2", "Correlation")
  
  ggplot2::ggplot(cor_df, ggplot2::aes(x = Var1, y = Var2, fill = Correlation)) +
    ggplot2::geom_tile(color = "white") +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.2f", Correlation)),
      size = 3
    ) +
    ggplot2::scale_fill_gradient2(
      low = "#3498db",
      mid = "white",
      high = "#e74c3c",
      midpoint = 0,
      limits = c(-1, 1)
    ) +
    ggplot2::labs(
      title = title,
      x = "",
      y = ""
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, size = 14, face = "bold"),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      panel.grid = ggplot2::element_blank()
    ) +
    ggplot2::coord_fixed()
}

#' Create Time Series Plot
#'
#' Generates a time series plot for tracking metrics over time.
#'
#' @param df A data frame with date and value columns
#' @param date_col Name of the date column
#' @param value_col Name of the value column
#' @param group_col Optional grouping variable for multiple series
#' @param title Plot title
#' @param smooth Logical, whether to add smoothing line
#'
#' @return A ggplot2 object
#' @export
plot_time_series <- function(df,
                              date_col,
                              value_col,
                              group_col = NULL,
                              title = "Time Series",
                              smooth = TRUE) {
  
  df[[date_col]] <- lubridate::as_date(df[[date_col]])
  
  if (is.null(group_col)) {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data[[date_col]], y = .data[[value_col]])) +
      ggplot2::geom_line(color = "#3498db", linewidth = 1) +
      ggplot2::geom_point(color = "#3498db", size = 2)
  } else {
    p <- ggplot2::ggplot(df, ggplot2::aes(
      x = .data[[date_col]], 
      y = .data[[value_col]],
      color = .data[[group_col]],
      group = .data[[group_col]]
    )) +
      ggplot2::geom_line(linewidth = 1) +
      ggplot2::geom_point(size = 2)
  }
  
  if (smooth) {
    p <- p + ggplot2::geom_smooth(
      method = "loess",
      se = TRUE,
      alpha = 0.2,
      linetype = "dashed"
    )
  }
  
  p +
    ggplot2::labs(
      title = title,
      x = "Date",
      y = value_col
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, size = 14, face = "bold"),
      axis.title = ggplot2::element_text(size = 12),
      legend.position = "bottom"
    )
}