# Tests for staging jobs run from auto reports (runStaging and runCronJob).
# Staging job rows, saving of staging data and logging are mocked, so no
# database infrastructure is needed.

make_staging_report <- function(
  registryName = "rapbase",
  packageName = "rapbase",
  functionName = ".testAutoReport",
  dataName = "stagedData"
) {
  data.frame(
    id = "1",
    synopsis = "Test staging",
    ownerName = "Tore Tester",
    ownerEmail = "tester@skde.no",
    frequency = "day",
    registryName = registryName,
    packageName = packageName,
    functionName = functionName,
    dataName = dataName,
    lastUpdate = "2025-01-01 00:00:00",
    stringsAsFactors = FALSE
  )
}

test_that("runStaging does nothing without a group", {
  with_mocked_bindings(
    loadRegData = function(...) stop("should not be called"),
    .package = "rapbase",
    {
      expect_message(runStaging(), "No group provided")
      expect_null(suppressMessages(runStaging()))
    }
  )
})

test_that("runStaging reports when there are no staging jobs for the group", {
  with_mocked_bindings(
    loadRegData = function(...) {
      make_staging_report(registryName = "otherReg", packageName = "otherReg")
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
    loadRegData = function(...) make_staging_report(),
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
  # staging function is called without arguments, so its defaults are used
  expect_true(any(grepl("aNum: 1", readLines(saves[[1]]$data))))
  expect_equal(logs, 1)
})

test_that("runStaging only processes staging jobs of the given group", {
  saves <- list()
  with_mocked_bindings(
    loadRegData = function(...) {
      rbind(
        make_staging_report(),
        make_staging_report(registryName = "otherReg", packageName = "otherReg")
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
    loadRegData = function(...) {
      rbind(
        make_staging_report(functionName = "noSuchFunction"),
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
