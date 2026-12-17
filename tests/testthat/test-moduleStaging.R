# Tests for the staging shiny module. Autoreport database access is mocked and
# the staging jobs table uses a temporary SQLite file (RSQLite), so
# no MySQL infrastructure is needed.

registryName <- "testReg"
userInfo <- list(
  name = "tester",
  fullName = "Tore Tester",
  email = "tester@skde.no",
  org = "000000"
)
stagingFunctions <- list(".testAutoReport", "rapbase::.testAutoReport")

out_html <- function(x) paste(as.character(x), collapse = " ")

make_mtimes <- function(names) {
  mtimes <- as.POSIXct(rep("2026-01-01 10:00:00", length(names)), tz = "UTC")
  names(mtimes) <- names
  mtimes
}

open_staging_db <- function(path) {
  list(con = DBI::dbConnect(RSQLite::SQLite(), path))
}

staging_db_exec <- function(path, sql) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, sql)
}

staging_db_query <- function(path, sql) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, sql)
}

make_staging_db <- function() {
  path <- tempfile(fileext = ".sqlite")
  staging_db_exec(
    path,
    paste0(
      "CREATE TABLE staging (id TEXT PRIMARY KEY, synopsis TEXT, ",
      "ownerName TEXT, ownerEmail TEXT, frequency TEXT, registryName TEXT, ",
      "packageName TEXT, functionName TEXT, dataName TEXT, ",
      "lastUpdate TEXT DEFAULT CURRENT_TIMESTAMP);"
    )
  )
  path
}

test_that("staging UI returns a tag list with namespaced inputs and outputs", {
  ui <- mod_staging_ui("staging")
  expect_true(inherits(ui, "shiny.tag.list"))
  html <- out_html(ui)
  for (id in c(
    "data_name", "staging_function", "stage_data", "register_autoreport",
    "staging_result", "refresh_sets", "staging_sets", "refresh_jobs",
    "staging_jobs"
  )) {
    expect_match(html, paste0("staging-", id), fixed = TRUE)
  }
})

test_that("staged datasets are listed with their modification time", {
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) c("RegData", "Other"),
    mtimeStagingData = function(registryName, dbTable) {
      make_mtimes(c("RegData", "Other"))
    },
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          html <- out_html(output$staging_sets)
          expect_match(html, "RegData", fixed = TRUE)
          expect_match(html, "Other", fixed = TRUE)
          expect_match(html, "2026-01-01", fixed = TRUE)
        }
      )
    }
  )
})

test_that("module reports when there are no staged datasets", {
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) character(),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          expect_match(
            out_html(output$staging_sets),
            "Ingen staged datasett.",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("module reports when staged datasets cannot be read", {
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) {
      stop("db unavailable")
    },
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          expect_match(
            output$staging_result,
            "Kunne ikke lese staged datasett: db unavailable",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("staging stores the result of the staging function", {
  saved <- NULL
  with_mocked_bindings(
    .testAutoReport = function(...) data.frame(a = 1:2),
    listStagingData = function(registryName, dbTable) character(),
    saveStagingData = function(registryName, dataName, data, dbTable) {
      saved <<- list(
        registryName = registryName,
        dataName = dataName,
        data = data,
        dbTable = dbTable
      )
      invisible(data)
    },
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(
            data_name = " RegData ",
            staging_function = "rapbase::.testAutoReport",
            stage_data = 1
          )
          expect_equal(saved$registryName, registryName)
          expect_equal(saved$dataName, "RegData")
          expect_equal(saved$data, data.frame(a = 1:2))
          expect_equal(saved$dbTable, "data")
          expect_match(
            output$staging_result,
            "Staging fullfort for datasett 'RegData'",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("staging reports an error from the staging function", {
  with_mocked_bindings(
    .testAutoReport = function(...) stop("kaboom"),
    listStagingData = function(registryName, dbTable) character(),
    saveStagingData = function(...) stop("should not be called"),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(
            data_name = "RegData",
            staging_function = "rapbase::.testAutoReport",
            stage_data = 1
          )
          expect_match(
            output$staging_result,
            "Staging feilet: kaboom",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("staging is not run without a dataset name", {
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) character(),
    saveStagingData = function(...) stop("should not be called"),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(
            data_name = "   ",
            staging_function = ".testAutoReport",
            stage_data = 1
          )
          expect_equal(
            output$staging_result,
            "Ingen staging kjørt i denne sesjonen."
          )
        }
      )
    }
  )
})

test_that("daily staging can be registered in staging and replaced", {
  skip_if_not_installed("RSQLite")
  dbPath <- make_staging_db()
  with_mocked_bindings(
    rapOpenDbConnection = function(...) open_staging_db(dbPath),
    listStagingData = function(registryName, dbTable) character(),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(
            data_name = "RegData",
            staging_function = ".testAutoReport",
            register_autoreport = 1
          )
          rows <- staging_db_query(dbPath, "SELECT * FROM staging")
          expect_equal(nrow(rows), 1)
          expect_equal(rows$registryName, registryName)
          expect_equal(rows$packageName, registryName)
          expect_equal(rows$functionName, ".testAutoReport")
          expect_equal(rows$dataName, "RegData")
          expect_equal(rows$ownerName, "Tore Tester")
          expect_equal(rows$ownerEmail, "tester@skde.no")
          expect_equal(rows$frequency, "day")
          expect_equal(
            rows$synopsis,
            "Nattlig staging: RegData (.testAutoReport)"
          )
          expect_match(output$staging_result, "Nattlig staging registrert", fixed = TRUE)

          # registering the same staging again replaces the existing row
          session$setInputs(register_autoreport = 2)
          expect_equal(
            nrow(staging_db_query(dbPath, "SELECT * FROM staging")),
            1
          )
        }
      )
    }
  )
})

test_that("refresh of staged datasets re-queries the staging database", {
  calls <- 0
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) {
      calls <<- calls + 1
      character()
    },
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          before <- calls
          session$setInputs(refresh_sets = 1)
          expect_gt(calls, before)
        }
      )
    }
  )
})

test_that("staging jobs in autoreport for the registry are listed", {
  skip_if_not_installed("RSQLite")
  dbPath <- make_staging_db()
  staging_db_exec(
    dbPath,
    paste0(
      "INSERT INTO staging (id, synopsis, ownerName, ownerEmail, frequency, ",
      "registryName, packageName, functionName, dataName) VALUES ",
      "('job1', 'Nattlig staging: RegData', 'Tore Tester', 'tester@skde.no', ",
      "'day', 'testReg', 'testReg', '.testAutoReport', 'RegData'), ",
      "('job2', 'Abonnement', 'Tore Tester', 'tester@skde.no', 'day', ",
      "'otherReg', 'otherReg', 'otherFun', 'Other');"
    )
  )
  with_mocked_bindings(
    rapOpenDbConnection = function(...) open_staging_db(dbPath),
    listStagingData = function(registryName, dbTable) character(),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(refresh_jobs = 1)
          html <- out_html(output$staging_jobs)
          expect_match(html, "Nattlig staging: RegData", fixed = TRUE)
          expect_false(grepl("Abonnement", html, fixed = TRUE))
        }
      )
    }
  )
})

test_that("staging jobs that cannot be read are reported", {
  with_mocked_bindings(
    rapOpenDbConnection = function(...) stop("no db connection"),
    listStagingData = function(registryName, dbTable) character(),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          expect_match(
            out_html(output$staging_jobs),
            "Kunne ikke lese staging-jobber: no db connection",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("staging job can be deleted from autoreport", {
  skip_if_not_installed("RSQLite")
  dbPath <- make_staging_db()
  staging_db_exec(
    dbPath,
    paste0(
      "INSERT INTO staging (id, synopsis, ownerName, ownerEmail, frequency, ",
      "registryName, packageName, functionName, dataName) VALUES ",
      "('job1', 'Nattlig staging: RegData', 'Tore Tester', 'tester@skde.no', ",
      "'day', 'testReg', 'testReg', '.testAutoReport', 'RegData');"
    )
  )
  with_mocked_bindings(
    rapOpenDbConnection = function(...) open_staging_db(dbPath),
    listStagingData = function(registryName, dbTable) character(),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(delete_job = "job1")
          session$setInputs(confirm_delete_job = 1)
          expect_equal(
            nrow(staging_db_query(dbPath, "SELECT id FROM staging")),
            0
          )
          expect_match(
            output$staging_result,
            "Slettet 1 staging-jobb(er)",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("error when deleting staging job from autoreport is reported", {
  with_mocked_bindings(
    rapOpenDbConnection = function(...) stop("db down"),
    listStagingData = function(registryName, dbTable) character(),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(delete_job = "job1")
          session$setInputs(confirm_delete_job = 1)
          expect_match(
            output$staging_result,
            "Sletting av staging-jobb feilet: db down",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("staged dataset is deleted when confirmed", {
  deleted <- NULL
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) character(),
    deleteStagingData = function(registryName, dataName, dbTable) {
      deleted <<- dataName
      TRUE
    },
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(delete_row = "RegData")
          session$setInputs(confirm_delete = 1)
          expect_equal(deleted, "RegData")
          expect_match(
            output$staging_result,
            "Slettet datasett 'RegData' i register 'testReg'.",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("missing staged dataset on delete is reported", {
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) character(),
    deleteStagingData = function(...) FALSE,
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(delete_row = "RegData")
          session$setInputs(confirm_delete = 1)
          expect_match(
            output$staging_result,
            "Fant ikke datasett 'RegData'",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("error when deleting staged dataset is reported", {
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) character(),
    deleteStagingData = function(...) stop("locked"),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          session$setInputs(delete_row = "RegData")
          session$setInputs(confirm_delete = 1)
          expect_match(
            output$staging_result,
            "Sletting feilet: locked",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("test cron job button is hidden by default", {
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) character(),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data"
        ),
        {
          expect_null(output$test_cron_job)
        }
      )
    }
  )
})

test_that("test cron job button is shown when enabled", {
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) character(),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data",
          testCronJobBtn = TRUE
        ),
        {
          expect_match(
            out_html(output$test_cron_job),
            "Test: kjør registrerte<br>staging-jobber"
          )
        }
      )
    }
  )
})

test_that("test cron job runs staging jobs for the registry", {
  ranGroup <- NULL
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) character(),
    runStaging = function(group = NULL) {
      ranGroup <<- group
      invisible(NULL)
    },
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data",
          testCronJobBtn = TRUE
        ),
        {
          session$setInputs(test_cron_job = 1)
          expect_equal(ranGroup, registryName)
          expect_match(
            output$staging_result,
            "Registrerte staging-jobber er kjørt.",
            fixed = TRUE
          )
        }
      )
    }
  )
})

test_that("error when running staging jobs from test cron job is reported", {
  with_mocked_bindings(
    listStagingData = function(registryName, dbTable) character(),
    runStaging = function(group = NULL) stop("boom"),
    .package = "rapbase",
    {
      shiny::testServer(
        mod_staging_server,
        args = list(
          stagingFunctions = stagingFunctions,
          user = userInfo,
          registryName = registryName,
          dbTable = "data",
          testCronJobBtn = TRUE
        ),
        {
          session$setInputs(test_cron_job = 1)
          expect_match(
            output$staging_result,
            "Kjøring av staging-jobber feilet: boom",
            fixed = TRUE
          )
        }
      )
    }
  )
})
