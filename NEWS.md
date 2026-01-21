# BioMedHR 0.1.0

## Initial Release

* Added data cleaning functions:
  - `normalize_names()`: Standardize patient name fields
  - `validate_dates()`: Validate and standardize date formats
  - `clean_health_records()`: Comprehensive data cleaning pipeline
  - `calculate_age()`: Calculate age from date of birth with categorization

* Added statistical analysis functions:
  - `demographic_summary()`: Generate demographic statistics
  - `detect_outliers()`: Identify outliers using IQR or Z-score methods
  - `cohort_comparison()`: Compare groups with appropriate statistical tests

* Added visualization functions:
  - `plot_age_distribution()`: Visualize age distribution with density overlay
  - `plot_gender_distribution()`: Create gender distribution bar charts
  - `plot_correlation_heatmap()`: Generate correlation heatmaps
  - `plot_time_series()`: Time series visualizations with smoothing

* Added utility functions:
  - `generate_synthetic_data()`: Create synthetic health records for testing
  - `%||%`: Null-coalescing operator

* Added interactive Shiny dashboard:
  - Data upload and preview
  - Interactive cleaning pipeline
  - Demographic visualizations
  - Statistical analysis tools
  - Outlier detection
  - Export functionality

* Added Quarto tutorial vignette

* Set up GitHub Actions CI/CD for automated testing