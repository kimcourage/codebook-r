upload_limit_mib <- 150L

# Construct without starting an HTTP server (also used by installation tests).
create_app <- function() {
  shiny::shinyApp(ui = codebookr_ui(), server = codebookr_server,
                 onStart = function() {
                   old <- options(shiny.maxRequestSize = upload_limit_mib * 1024^2)
                   shiny::onStop(function() options(old))
                 })
}

#' Launch CodebookR
#'
#' Start CodebookR on your computer. In the Shiny app, compare survey responses
#' with your codebook and preview changes before you decide which steps to apply.
#'
#' You only need the \pkg{ellmer} package and an API key if you want an AI
#' provider to read the codebook and suggest steps.
#'
#' @param launch.browser Set to \code{FALSE} to start the app without opening a browser.
#' @param host IP address for the app. The default restricts access to this computer.
#' @param port Port number. Leave this as \code{NULL} to let Shiny choose a port.
#' @return The value returned by \code{shiny::runApp()}, invisibly.
#' @examples
#' if (interactive()) run_app()
#' @export
run_app <- function(launch.browser = TRUE, host = "127.0.0.1", port = NULL) {
  shiny::runApp(create_app(), launch.browser = launch.browser, host = host, port = port)
}

example_path <- function(name) {
  system.file("examples", name, package = "codebookr", mustWork = TRUE)
}
