BioMedHR is a comprehensive R toolkit for processing, analyzing, and visualizing biomedical health records data. Built with reproducibility and ease-of-use in mind, it provides functions for data cleaning, demographic analysis, statistical testing, and publication-ready visualizations.
Features

Data Cleaning Pipeline: Automated name normalization, date validation, and placeholder removal
Demographic Analysis: Comprehensive summary statistics with age calculations and stratification
Statistical Testing: Cohort comparisons with automatic test selection (t-test, Wilcoxon, Chi-square, Fisher's exact)
Outlier Detection: IQR and Z-score methods with visualization
Publication-Ready Visualizations: ggplot2-based plots for age distributions, correlations, time series
Interactive Dashboard: Shiny application for exploratory data analysis
Reproducible Workflows: Quarto notebooks for documentation and reporting

Installation
You can install the development version of BioMedHR from GitHub with:
r# install.packages("devtools")
devtools::install_github("abhinavvpundirr/BioMedHR")
Quick Start
rlibrary(BioMedHR)

# Generate sample data
patients <- generate_synthetic_data(n = 1000)

# Clean the data
patients_clean <- clean_health_records(
  patients,
  name_cols = c("first_name", "last_name"),
  date_cols = c("dob", "visit_date"),
  remove_placeholders = TRUE
)

# Calculate ages
patients_clean$age <- calculate_age(patients_clean$dob)

# Generate demographic summary
demo_stats <- demographic_summary(patients_clean, age_col = "age", gender_col = "gender")
print(demo_stats$age_statistics)

# Create visualizations
plot_age_distribution(patients_clean$age, title = "Patient Age Distribution")
plot_gender_distribution(patients_clean$gender)

# Detect outliers
bp_outliers <- detect_outliers(patients_clean$systolic_bp, method = "iqr")
print(bp_outliers)

# Compare cohorts
comparison <- cohort_comparison(
  patients_clean, 
  group_var = "gender",
  numeric_vars = c("systolic_bp", "bmi", "cholesterol")
)
print(comparison)
Interactive Dashboard
Launch the interactive Shiny dashboard:
rBioMedHR::run_dashboard()
The dashboard provides:

Data upload and preview
Interactive cleaning pipeline
Demographic visualizations
Statistical analysis tools
Outlier detection
Export functionality

Documentation

Package Documentation
Getting Started Vignette
Function Reference

Key Functions
FunctionDescriptionnormalize_names()Standardize patient name fieldsvalidate_dates()Validate and standardize date formatsclean_health_records()Comprehensive data cleaning pipelinecalculate_age()Calculate age from date of birthdemographic_summary()Generate demographic statisticsdetect_outliers()Identify outliers using IQR or Z-scorecohort_comparison()Compare groups with appropriate statistical testsplot_age_distribution()Visualize age distributionplot_correlation_heatmap()Create correlation heatmapsplot_time_series()Time series visualizations
Project Structure
BioMedHR/
├── R/
│   ├── data_processing.R    # Data cleaning functions
│   ├── analysis.R           # Statistical analysis functions
│   ├── visualization.R      # ggplot2 visualization functions
│   └── utils.R              # Utility functions
├── tests/testthat/          # Unit tests
├── inst/shiny/              # Shiny dashboard application
├── man/                     # Documentation (auto-generated)
└── .github/workflows/       # GitHub Actions CI/CD
Development
Running Tests
rdevtools::test()
Building Documentation
rdevtools::document()
pkgdown::build_site()
Code Style
This package follows the tidyverse style guide. Use lintr to check for style issues:
rlintr::lint_package()
Contributing
Contributions are welcome! Please feel free to submit a Pull Request. For major changes, please open an issue first to discuss what you would like to change.

Fork the repository
Create your feature branch (git checkout -b feature/AmazingFeature)
Commit your changes (git commit -m 'Add some AmazingFeature')
Push to the branch (git push origin feature/AmazingFeature)
Open a Pull Request

License
MIT License - see the LICENSE file for details.
Author
Abhinav Pundir
Research Services Professional
Department of Biomedical Informatics
University of Colorado Anschutz Medical Campus

Email: abhinav.pundir@ucdenver.edu
GitHub: github.com/abhinavvpundirr

Citation
If you use BioMedHR in your research, please cite:
bibtex@software{pundir2025biomedhr,
  author = {Pundir, Abhinav},
  title = {BioMedHR: Biomedical Health Records Analysis Toolkit},
  year = {2025},
  url = {https://github.com/abhinavvpundirr/BioMedHR}
}
Acknowledgments

University of Colorado Department of Biomedical Informatics
The R Community and tidyverse developers