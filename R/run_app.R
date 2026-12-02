#' Run the reprokit app
#'
#' Starts the reprokit app in your browser. The app is a front end to the functions in this
#' package. "Check Paper" checks whether numbers reported in a paper are consistent with
#' each other ([check_reported()]). "Publish data" helps an author who cannot share the raw data
#' find the summary numbers that make the analysis reproducible ([sufficient_stats()] and
#' [appendix()]), from a CSV file, a model saved from R, a practice dataset or only the reported
#' numbers. "Help" has practice examples, how it works and coverage. The app does no statistics of
#' its own.
#'
#' The app is installed with the package, in the `app` folder of the installation. Installing
#' reprokit installs the packages it needs. A browser version, with nothing to install, runs at
#' <https://dm-k1.github.io/reprokit/app/>; starting it takes about 1 to 2 minutes.
#'
#' @param ... Passed on to [shiny::runApp()], for example `port` or `launch.browser`.
#' @return Does not return while the app runs; see [shiny::runApp()].
#' @export
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
run_app <- function(...) {
  app_dir <- system.file("app", package = "reprokit")
  if (!nzchar(app_dir)) {
    stop("Cannot find the app folder in the reprokit installation.", call. = FALSE)
  }
  shiny::runApp(app_dir, ...)
}

# The app's other packages (htmltools included) are called from inst/app, not from R/.
# Importing them here, and only here, records them as dependencies without any of the
# statistics code using them (ADR 0033).
#' @importFrom bslib bs_theme
#' @importFrom commonmark markdown_html
#' @importFrom fontawesome fa
#' @importFrom htmltools bindFillRole
#' @importFrom yaml read_yaml
NULL
