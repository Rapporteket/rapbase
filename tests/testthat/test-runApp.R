test_that("runRegistryApp constructs a Shiny app from package functions", {
  captured <- NULL

  testthat::local_mocked_bindings(
    shinyApp = function(ui, server) {
      captured <<- list(ui = ui, server = server)
      captured
    },
    .package = "shiny"
  )

  app <- runRegistryApp(
    package = "rapbase",
    serverFunction = "halloRapporteket",
    uiFunction = "appNavbarUserWidget",
    browser = FALSE,
    logAsJson = FALSE
  )

  expect_identical(app$ui, utils::getFromNamespace("appNavbarUserWidget", "rapbase"))
  expect_identical(app$server, utils::getFromNamespace("halloRapporteket", "rapbase"))
})

test_that("runRegistryApp can set up JSON logging", {
  logging_setup <- FALSE

  testthat::local_mocked_bindings(
    loggerSetup = function(...) {
      logging_setup <<- TRUE
    },
    .package = "rapbase"
  )
  testthat::local_mocked_bindings(
    shinyApp = function(ui, server) {
      list(ui = ui, server = server)
    },
    .package = "shiny"
  )

  runRegistryApp(
    package = "rapbase",
    serverFunction = "halloRapporteket",
    uiFunction = "appNavbarUserWidget",
    logAsJson = TRUE
  )

  expect_true(logging_setup)
})

test_that("runRegistryApp enables browser launch when requested", {
  old_browser <- getOption("shiny.launch.browser")
  withr::defer(options(shiny.launch.browser = old_browser))

  testthat::local_mocked_bindings(
    shinyApp = function(ui, server) {
      list(ui = ui, server = server)
    },
    .package = "shiny"
  )

  runRegistryApp(
    package = "rapbase",
    serverFunction = "halloRapporteket",
    uiFunction = "appNavbarUserWidget",
    browser = TRUE,
    logAsJson = FALSE
  )

  expect_true(getOption("shiny.launch.browser"))
})
