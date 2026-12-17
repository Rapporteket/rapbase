#' Run a Shiny app with the specified server and UI functions.
#'
#' @param package The name of the R package containing
#'  the server and UI functions.
#' @param serverFunction The server function for the Shiny app.
#' @param uiFunction The UI function for the Shiny app.
#' @param browser Logical indicating whether to launch the app in the browser.
#' @param logAsJson Logical indicating whether to log messages as JSON.
#'
#' @return A Shiny app object that can be run with `shiny::shinyApp()`.
#' @export
runRegistryApp <- function(
  package,
  serverFunction = "app_server",
  uiFunction = "app_ui",
  browser = FALSE,
  logAsJson = TRUE
) {
  appLogger(
    session = NULL,
    msg = paste0(
      "Starting app with package ", package,
      ", server function ", serverFunction,
      " and UI function ", uiFunction
    )
  )
  if (logAsJson) {
    loggerSetup()
  }
  if (browser) {
    options(shiny.launch.browser = TRUE)
  }
  if (!capabilities()["cairo"]) {
    knitr::opts_chunk$set(dev = "svglite")
  }
  shiny::shinyApp(
    ui = utils::getFromNamespace(uiFunction, package),
    server = utils::getFromNamespace(serverFunction, package)
  )
}
