#' Run the QualiCodeR app
#'
#' @param launch.browser Open the app in your default browser? (Chrome or Edge recommended.)
#' @param ... Passed on to [shiny::runApp()], for example `port = 3838`.
#' @export
run_app <- function(launch.browser = TRUE, ...) {
  shiny::addResourcePath("qcoder-assets", system.file("www", package = "QualiCodeR"))
  shiny::runApp(shiny::shinyApp(app_ui(), app_server), launch.browser = launch.browser, ...)
}
