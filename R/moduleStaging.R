#' Shiny module for staging preprocessed registry data
#'
#' @param id Character string module namespace
#' @return A shiny app ui object
#' @export
mod_staging_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::h2("Datastaging"),
    shiny::p(
      "Denne modulen lar deg stasje preprosessert registerdata.
      Du m\u00e5 selv definere ulike staging-funksjoner som returnerer
      et ferdig data frame som lagres i staging-databasen.
      Navnet p\u00e5 disse funksjonene settes som input i serverdelen av modulen.
      Du kan ogs\u00e5 registrere nattlig kj\u00f8ring av staging-jobber
      som vil kj\u00f8re staging-jobbene automatisk hver natt."
    ),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        width = 3,
        shiny::selectizeInput(
          inputId = ns("data_name"),
          label = "Navn p\u00e5 staged datasett:",
          choices = "RegData",
          selected = "RegData",
          options = list(create = TRUE)
        ),
        shiny::selectInput(
          inputId = ns("staging_function"),
          label = "Stagingfunksjon:",
          choices = NULL
        ),
        shiny::actionButton(
          inputId = ns("stage_data"),
          label = "Lagre i staging-database",
          class = "btn-primary",
          style = "margin-bottom: 10px;",
          icon = shiny::icon("database")
        ),
        shiny::actionButton(
          inputId = ns("register_autoreport"),
          label = "Registrer nattlig staging",
          style = "margin-bottom: 10px;",
          icon = shiny::icon("save")
        ),
        shiny::uiOutput(outputId = ns("test_cron_job"))
      ),
      shiny::mainPanel(
        shiny::verbatimTextOutput(outputId = ns("staging_result")),
        shiny::tags$hr(),
        shiny::h4("Tilgjengelige staged datasett"),
        shiny::actionButton(
          inputId = ns("refresh_sets"),
          label = "Oppdater liste",
          icon = shiny::icon("rotate")
        ),
        shiny::tags$br(),
        shiny::tags$br(),
        shiny::uiOutput(outputId = ns("staging_sets")),
        shiny::tags$hr(),
        shiny::h4("Registrerte staging-jobber"),
        shiny::actionButton(
          inputId = ns("refresh_jobs"),
          label = "Oppdater liste",
          icon = shiny::icon("rotate")
        ),
        shiny::tags$br(),
        shiny::tags$br(),
        shiny::uiOutput(outputId = ns("staging_jobs"))
      )
    )
  )
}

#' Server logic for staging module
#'
#' @param id Character string module namespace
#' @param stagingFunctions Character vector with names of exported functions returning a finished data frame to stage
#' @param user Shiny user object used as owner of staging jobs
#' @param registryName Character string registry name used in staging database
#' @param dbTable Character string table name in staging database
#' @param dbType Character string database type, either "mysql" or "sqlite"
#' @param testCronJobBtn Logical, if TRUE a button to test running registered staging jobs is shown
#' @return A shiny app server object
#' @export
mod_staging_server <- function(
  id,
  stagingFunctions,
  user,
  registryName = Sys.getenv("SHINYPROXY_APPID"),
  dbTable = Sys.getenv("SHINYPROXY_APPID"),
  dbType = "mysql",
  testCronJobBtn = FALSE
) {
  shiny::moduleServer(
    id,
    function(input, output, session) {
      staging_choices <- unlist(stagingFunctions)

      shiny::observe({
        shiny::updateSelectInput(
          session,
          inputId = "staging_function",
          choices = staging_choices,
          selected = staging_choices[1]
        )
      })

      stage_status <- shiny::reactiveVal("Ingen staging kj\u00f8rt i denne sesjonen.")

      refresh_token <- shiny::reactiveVal(0)

      staged_sets <- shiny::reactive({
        refresh_token()
        names <- tryCatch(
          rapbase::listStagingData(registryName, dbTable = dbTable),
          error = function(e) {
            stage_status(paste("Kunne ikke lese staged datasett:", e$message))
            character()
          }
        )
        if (length(names) == 0) {
          return(data.frame(Datasett = character(), Sist_oppdatert = character()))
        }

        mtimes <- rapbase::mtimeStagingData(registryName, dbTable = dbTable)
        data.frame(
          Datasett = names,
          Sist_oppdatert = as.character(mtimes[names]),
          stringsAsFactors = FALSE
        )
      })

      shiny::observe({
        shiny::updateSelectizeInput(
          session,
          inputId = "data_name",
          choices = staged_sets()$Datasett,
          selected = shiny::isolate(input$data_name)
        )
      })

      shiny::observeEvent(input$stage_data, {
        data_name <- trimws(shiny::req(input$data_name))
        staging_function <- shiny::req(input$staging_function)
        shiny::req(nzchar(data_name), staging_function %in% staging_choices)

        stage_status(paste0("Kj\u00f8rer staging-funksjon '", staging_function, "'..."))

        save_result <- tryCatch(
          {
            stage_fun <- if (grepl("::", staging_function)) {
              .getFun(staging_function)
            } else {
              .getFun(paste0(registryName, "::", staging_function))
            }
            staged_data <- stage_fun()

            rapbase::saveStagingData(
              registryName = registryName,
              dataName = data_name,
              data = staged_data,
              dbTable = dbTable
            )
          },
          error = function(e) {
            e
          }
        )

        if (identical(save_result, FALSE)) {
          save_result <- simpleError("Datasettet kunne ikke lagres.")
        }
        if (inherits(save_result, "error")) {
          stage_status(paste("Staging feilet:", save_result$message))
          shiny::showNotification(stage_status(), type = "error")
          return(invisible(NULL))
        }

        stage_status(
          paste0(
            "Staging fullfort for datasett '",
            data_name,
            "' i register '",
            registryName,
            "'."
          )
        )
        refresh_token(refresh_token() + 1)
        shiny::showNotification("Data lagret i staging-database.", type = "message")
      })

      shiny::observeEvent(input$register_autoreport, {
        data_name <- trimws(shiny::req(input$data_name))
        staging_function <- shiny::req(input$staging_function)
        shiny::req(nzchar(data_name), staging_function %in% staging_choices)

        user_value <- function(x) if (is.function(x)) x()[1] else x[1]
        owner_name <- user_value(user$fullName)
        owner_email <- user_value(user$email)

        dbList <- rapbase::rapOpenDbConnection("autoreport", dbType)
        on.exit(rapbase::rapCloseDbConnection(dbList$con), add = TRUE)

        # Fjerner eventuelle duplikater for samme staging foer ny rad settes inn
        DBI::dbWithTransaction(dbList$con, {
          DBI::dbExecute(
            dbList$con,
            "DELETE FROM staging WHERE registryName = ?
            AND functionName = ? AND dataName = ?",
            params = list(registryName, staging_function, data_name)
          )
          DBI::dbExecute(
            dbList$con,
            paste0(
              "INSERT INTO staging (id, synopsis, ownerName, ownerEmail, ",
              "frequency, registryName, packageName, functionName, dataName) ",
              "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
            ),
            params = list(
              paste0("staging_", format(Sys.time(), "%Y%m%d%H%M%OS6")),
              paste0("Nattlig staging: ", data_name, " (", staging_function, ")"),
              owner_name,
              owner_email,
              "day",
              registryName,
              registryName,
              staging_function,
              data_name
            )
          )
        })

        stage_status(
          paste0("Nattlig staging registrert for datasett '", data_name, "'.")
        )
        refresh_token(refresh_token() + 1)
        shiny::showNotification("Nattlig staging registrert.", type = "message")
      })

      pending_delete <- shiny::reactiveVal(NULL)

      show_delete_modal <- function(data_name) {
        pending_delete(data_name)
        shiny::showModal(
          shiny::modalDialog(
            title = "Slett staged datasett",
            paste0(
              "Slette datasett '",
              data_name,
              "' i register '",
              registryName,
              "'? Dette kan ikke angres."
            ),
            footer = shiny::tagList(
              shiny::modalButton("Avbryt"),
              shiny::actionButton(
                session$ns("confirm_delete"),
                "Slett", class = "btn-danger"
              )
            )
          )
        )
      }

      shiny::observeEvent(input$delete_row, {
        show_delete_modal(input$delete_row)
      })

      shiny::observeEvent(input$confirm_delete, {
        data_name <- shiny::req(pending_delete())
        shiny::removeModal()

        deleted <- tryCatch(
          rapbase::deleteStagingData(
            registryName = registryName,
            dataName = data_name,
            dbTable = dbTable
          ),
          error = function(e) e
        )

        if (inherits(deleted, "error")) {
          stage_status(paste("Sletting feilet:", deleted$message))
          shiny::showNotification(stage_status(), type = "error")
          return(invisible(NULL))
        }

        if (!isTRUE(deleted)) {
          stage_status(
            paste0("Fant ikke datasett '", data_name, "' i register '", registryName, "'.")
          )
          shiny::showNotification(stage_status(), type = "warning")
          return(invisible(NULL))
        }

        stage_status(
          paste0("Slettet datasett '", data_name, "' i register '", registryName, "'.")
        )
        refresh_token(refresh_token() + 1)
        shiny::showNotification("Datasett slettet.", type = "message")
      })

      shiny::observeEvent(input$refresh_sets, {
        refresh_token(refresh_token() + 1)
      })

      shiny::observeEvent(input$refresh_jobs, {
        refresh_token(refresh_token() + 1)
      })

      output$test_cron_job <- shiny::renderUI({
        if (!testCronJobBtn) {
          return(NULL)
        }
        shiny::actionButton(
          inputId = session$ns("test_cron_job"),
          label = shiny::HTML("Test: kj\u00f8r registrerte<br>staging-jobber"),
          class = "btn-warning",
          shiny::icon("play")
        )
      })

      shiny::observeEvent(input$test_cron_job, {
        stage_status("Kj\u00f8rer registrerte staging-jobber...")
        result <- tryCatch(
          {
            runStaging(group = registryName)
            "Registrerte staging-jobber er kj\u00f8rt."
          },
          error = function(e) {
            paste("Kj\u00f8ring av staging-jobber feilet:", e$message)
          }
        )
        stage_status(result)
        refresh_token(refresh_token() + 1)
        shiny::showNotification(result, type = "message")
      })

      staging_jobs <- shiny::reactive({
        refresh_token()
        tryCatch(
          {
            dbList <- rapbase::rapOpenDbConnection("autoreport", dbType)
            on.exit(rapbase::rapCloseDbConnection(dbList$con), add = TRUE)
            DBI::dbGetQuery(
              dbList$con,
              paste0(
                "SELECT id, synopsis, functionName, lastUpdate FROM staging ",
                "WHERE registryName = ? ORDER BY lastUpdate, id"
              ),
              params = list(registryName)
            )
          },
          error = function(e) e
        )
      })

      pending_job_delete <- shiny::reactiveVal(NULL)

      shiny::observeEvent(input$delete_job, {
        pending_job_delete(input$delete_job)
        shiny::showModal(
          shiny::modalDialog(
            title = "Slett staging-jobb",
            "Slette denne staging-jobben? Dette kan ikke angres.",
            footer = shiny::tagList(
              shiny::modalButton("Avbryt"),
              shiny::actionButton(
                session$ns("confirm_delete_job"),
                "Slett",
                class = "btn-danger"
              )
            )
          )
        )
      })

      shiny::observeEvent(input$confirm_delete_job, {
        job_id <- shiny::req(pending_job_delete())
        shiny::removeModal()

        removed <- tryCatch(
          {
            dbList <- rapbase::rapOpenDbConnection("autoreport", dbType)
            on.exit(rapbase::rapCloseDbConnection(dbList$con), add = TRUE)
            DBI::dbExecute(
              dbList$con,
              "DELETE FROM staging WHERE id = ? AND registryName = ?",
              params = list(job_id, registryName)
            )
          },
          error = function(e) e
        )

        if (inherits(removed, "error")) {
          stage_status(paste("Sletting av staging-jobb feilet:", removed$message))
          shiny::showNotification(stage_status(), type = "error")
          return(invisible(NULL))
        }

        stage_status(paste0("Slettet ", removed, " staging-jobb(er)."))
        refresh_token(refresh_token() + 1)
        shiny::showNotification("Staging-jobb slettet.", type = "message")
      })

      output$staging_result <- shiny::renderText({
        stage_status()
      })

      output$staging_sets <- shiny::renderUI({
        df <- staged_sets()
        if (nrow(df) == 0) {
          return(shiny::p("Ingen staged datasett."))
        }

        rows <- lapply(seq_len(nrow(df)), function(i) {
          shiny::tags$tr(
            shiny::tags$td(df$Datasett[i]),
            shiny::tags$td(df$Sist_oppdatert[i]),
            shiny::tags$td(
              shiny::tags$button(
                "Slett",
                type = "button",
                class = "btn btn-danger btn-sm",
                onclick = sprintf(
                  "Shiny.setInputValue('%s', %s, {priority: 'event'})",
                  session$ns("delete_row"),
                  as.character(jsonlite::toJSON(df$Datasett[i], auto_unbox = TRUE))
                )
              )
            )
          )
        })

        shiny::tags$table(
          class = "table table-striped",
          shiny::tags$thead(
            shiny::tags$tr(
              shiny::tags$th("Datasett"),
              shiny::tags$th("Sist oppdatert"),
              shiny::tags$th("")
            )
          ),
          shiny::tags$tbody(rows)
        )
      })

      output$staging_jobs <- shiny::renderUI({
        jobs <- staging_jobs()
        if (inherits(jobs, "error")) {
          return(shiny::p(paste("Kunne ikke lese staging-jobber:", jobs$message)))
        }
        if (nrow(jobs) == 0) {
          return(shiny::p("Ingen staging-jobber registrert."))
        }

        rows <- lapply(seq_len(nrow(jobs)), function(i) {
          shiny::tags$tr(
            shiny::tags$td(jobs$synopsis[i]),
            shiny::tags$td(jobs$functionName[i]),
            shiny::tags$td(as.character(jobs$lastUpdate[i])),
            shiny::tags$td(
              shiny::tags$button(
                "Slett",
                type = "button",
                class = "btn btn-danger btn-sm",
                onclick = sprintf(
                  "Shiny.setInputValue('%s', %s, {priority: 'event'})",
                  session$ns("delete_job"),
                  as.character(jsonlite::toJSON(jobs$id[i], auto_unbox = TRUE))
                )
              )
            )
          )
        })

        shiny::tags$table(
          class = "table table-striped",
          shiny::tags$thead(
            shiny::tags$tr(
              shiny::tags$th("Beskrivelse"),
              shiny::tags$th("Funksjon"),
              shiny::tags$th("Sist oppdatert"),
              shiny::tags$th("")
            )
          ),
          shiny::tags$tbody(rows)
        )
      })
    }
  )
}
