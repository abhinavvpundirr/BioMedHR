#' Launch BioMedHR Interactive Dashboard
#'
#' Opens the interactive Shiny dashboard for exploring and analyzing
#' biomedical health records data. The dashboard provides tools for
#' data upload, cleaning, visualization, and statistical analysis.
#'
#' @param launch.browser Logical. If TRUE, the app will open in a browser.
#'   Default is TRUE.
#'
#' @return This function does not return a value. It launches a Shiny app.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Launch the dashboard
#' run_dashboard()
#' }
run_dashboard <- function(launch.browser = TRUE) {
  app_dir <- system.file("shiny", package = "BioMedHR")
  

  if (app_dir == "") {
    stop(
      "Could not find Shiny app directory. ",
      "Try re-installing the BioMedHR package.",
      call. = FALSE
    )
  }
  
  shiny::runApp(
    appDir = app_dir,
    launch.browser = launch.browser,
    display.mode = "normal"
  )
}