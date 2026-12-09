# Tests for staging jobs run from auto reports (runStaging and runCronJob).
# Auto report data, saving of staging data and logging are mocked, so no
# database infrastructure is needed.

make_staging_report <- function(
  type = "staging",
  package = "rapbase",
  fun = ".testAutoReport",
  params = "{\"name\": \"stagedData\", \"aNum\": \"3\"}"
) {
  data.frame(
    id = "1",
    synopsis = "Test staging",
    package = package,
    fun = fun,
    params = params,
    owner = "tester",
    ownerName = "Tore Tester",
    email = "tester@skde.no",
    organization = "000000",
    interval = "day",
    intervalName = "Daglig",
    type = type,
    startDate = "2025-01-01",
    stringsAsFactors = FALSE
  )
}

test_that("runStaging does nothing without a group", {
  with_mocked_bindings(
    readAutoReportData = function() stop("should not be called"),
    .package = "rapbase",
    {
      expect_message(runStaging(), "No group provided")
      expect_null(suppressMessages(runStaging()))
    }
  )
})

test_that("runStaging reports when there are no staging jobs for the group", {
  with_mocked_bindings(
    readAutoReportData = function() {
      rbind(
        make_staging_report(type = "subscription"),
        make_staging_report(package = "otherReg")
      )
    },
    saveStagingData = function(...) stop("should not be called"),
    .package = "rapbase",
    {
      expect_message(
        runStaging(group = "rapbase"),
        "There are no staging reports to be processed"
      )
      expect_null(suppressMessages(runStaging(group = "rapbase")))
    }
  )
})

test_that("runStaging saves the result of a staging job and logs it", {
  saves <- list()
  logs <- 0
  with_mocked_bindings(
    readAutoReportData = function() make_staging_report(),
    saveStagingData = function(registryName, dataName, data, dbTable = "data") {
      saves[[length(saves) + 1]] <<- list(
        registryName = registryName,
        dataName = dataName,
        data = data,
        dbTable = dbTable
      )
      invisible(data)
    },
    autLogger = function(...) {
      logs <<- logs + 1
      invisible(NULL)
    },
    .package = "rapbase",
    {
      expect_message(
        runStaging(group = "rapbase"),
        "Finished processing of staging reports"
      )
    }
  )

  expect_length(saves, 1)
  expect_equal(saves[[1]]$registryName, "rapbase")
  expect_equal(saves[[1]]$dataName, "stagedData")
  expect_equal(saves[[1]]$dbTable, "rapbase")
  # aNum parameter is passed on to the staging function
  expect_true(any(grepl("aNum: 3", readLines(saves[[1]]$data))))
  expect_equal(logs, 1)
})

test_that("runStaging only processes staging jobs of the given group", {
  saves <- list()
  with_mocked_bindings(
    readAutoReportData = function() {
      rbind(
        make_staging_report(),
        make_staging_report(package = "otherReg"),
        make_staging_report(type = "subscription")
      )
    },
    saveStagingData = function(registryName, dataName, data, dbTable = "data") {
      saves[[length(saves) + 1]] <<- list(registryName = registryName)
      invisible(data)
    },
    autLogger = function(...) invisible(NULL),
    .package = "rapbase",
    {
      suppressMessages(runStaging(group = "rapbase"))
    }
  )

  expect_length(saves, 1)
  expect_equal(saves[[1]]$registryName, "rapbase")
})

test_that("runStaging warns on a failing staging job and continues", {
  saves <- list()
  with_mocked_bindings(
    readAutoReportData = function() {
      rbind(
        make_staging_report(fun = "noSuchFunction"),
        make_staging_report()
      )
    },
    saveStagingData = function(registryName, dataName, data, dbTable = "data") {
      saves[[length(saves) + 1]] <<- list(registryName = registryName)
      invisible(data)
    },
    autLogger = function(...) invisible(NULL),
    .package = "rapbase",
    {
      expect_warning(
        suppressMessages(runStaging(group = "rapbase")),
        "could not be processed"
      )
    }
  )

  expect_length(saves, 1)
})

test_that("runCronJob runs staging before auto reports for the group", {
  calls <- character()
  with_mocked_bindings(
    runStaging = function(group = NULL) {
      calls <<- c(calls, paste("runStaging", group))
      invisible(NULL)
    },
    runAutoReport = function(group = NULL, ...) {
      calls <<- c(calls, paste("runAutoReport", group))
      invisible(NULL)
    },
    .package = "rapbase",
    {
      expect_null(runCronJob(group = "rapbase"))
    }
  )

  expect_equal(calls, c("runStaging rapbase", "runAutoReport rapbase"))
})
