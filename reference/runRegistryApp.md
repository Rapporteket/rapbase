# Run a Shiny app with the specified server and UI functions.

Run a Shiny app with the specified server and UI functions.

## Usage

``` r
runRegistryApp(
  package,
  serverFunction = "app_server",
  uiFunction = "app_ui",
  browser = FALSE,
  logAsJson = TRUE
)
```

## Arguments

- package:

  Character string specifying the name of the R package containing the
  server and UI functions.

- serverFunction:

  Character string specifying the server function for the Shiny app.

- uiFunction:

  Character string specifying the UI function for the Shiny app.

- browser:

  Logical indicating whether to launch the app in the browser.

- logAsJson:

  Logical indicating whether to log messages as JSON.

## Value

A Shiny app object that can be run with \`shiny::shinyApp()\`.
