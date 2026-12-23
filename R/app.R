#' Open the oxidizr App
#'
#' Analyze a study in the browser: load a CSV or Excel file, match its columns,
#' choose the control trial, the constants and the measurement uncertainty, and
#' export the results. The app runs [analyze_oxidation()] and can export the R
#' script that gives the same results.
#'
#' @param ... Options of [shiny::runApp()], for example `port` or
#'   `launch.browser`.
#'
#' @return A Shiny app object. Printing it starts the app.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
run_app <- function(...) {
  needed <- c("shiny", "bslib")
  absent <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent) > 0) {
    cli::cli_abort("Install {.pkg {absent}} to open the app.")
  }
  shiny::shinyAppDir(system.file("app", package = "oxidizr"), options = list(...))
}
