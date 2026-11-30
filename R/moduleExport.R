#' Export module user interface
#'
#' Creates the Shiny UI elements used to configure and download an encrypted
#' registry database or table export.
#'
#' @param id Character string providing the Shiny module namespace.
#'
#' @return A `shiny.tag.list` containing the module UI elements.
#' @export
#'
#' @examples
#' ui <- shiny::fluidPage(
#'   exportUCInput("export")
#' )
exportUCInput <- function(id) {
  shiny::tagList(
    shiny::uiOutput(shiny::NS(id, "exportPidUI")),
    shiny::uiOutput(shiny::NS(id, "exportKeyUI")),
    shiny::uiOutput(shiny::NS(id, "exportFullDbOrTable")),
    shiny::uiOutput(shiny::NS(id, "exportTable")),
    shiny::uiOutput(shiny::NS(id, "exportCompressUI")),
    shiny::uiOutput(shiny::NS(id, "exportDownloadUI"))
  )
}

#' Export module server
#'
#' Implements server logic for selecting a GitHub user and public key,
#' configuring a registry export, encrypting the export file, and providing it
#' as a Shiny download.
#'
#' @param id Character string providing the Shiny module namespace.
#' @param dbName Character string or reactive value defining the registry
#'   database name. If set to `"data"`, the database name is obtained from the
#'   `MYSQL_DB_DATA` environment variable.
#' @param teamName Character string defining the GitHub team containing users
#'   eligible to receive exports. Defaults to `dbName` when `dbName` is a
#'   character string.
#' @param eligible Logical or reactive logical defining whether export
#'   functionality is available. Defaults to `shiny::reactiveVal(TRUE)`.
#'
#' @return A Shiny module server function.
#' @export
#'
#' @examples
#' server <- function(input, output, session) {
#'   exportUCServer("export", dbName = "rapbase")
#' }
exportUCServer <- function(
  id, dbName, teamName = NULL,
  eligible = shiny::reactiveVal(TRUE)
) {
  if (!shiny::is.reactive(eligible)) {
    # make eligible reactive if not already
    eligible <- shiny::reactiveVal(eligible)
  }

  if (!shiny::is.reactive(dbName)) {
    if (is.null(teamName)) {
      teamName <- dbName
    }
    # make dbName reactive if not already
    dbName <- shiny::reactiveVal(dbName)
  }

  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    pubkey <- shiny::reactive({
      shiny::req(input$exportPid)
      keys <- getGithub("keys", input$exportPid)
      sship::pubkey_filter(keys, "rsa")
    })

    encFile <- shiny::reactive({
      shiny::req(dbName(), input$exportKey)
      shiny::showModal(
        shiny::modalDialog(
          "Forbereder nedlasting...",
          footer = NULL,
          easyClose = FALSE
        )
      )
      if (input$fullDb == "Database") {
        if (length(input$dataTabDb) > 0 & length(meta()) > 0) {
          dropTabs <- setdiff(names(meta()), input$dataTabDb)
        } else {
          dropTabs <- NULL
        }
        f <- exportDb(
          dbName(),
          dropTabs = dropTabs,
          tableNames = input$dataTabDb,
          compress = input$exportCompress,
          session = session
        )
      } else {
        f <- queryToFile(
          dbName(),
          tableName = input$dataTab,
          downloadDataQuery(),
          format = input$dataTabType,
          compress = input$exportCompress,
          session = session
        )
      }

      message(paste("Plain file size:", file.size(f)))
      ef <- sship::enc(
        filename      = f,
        pid           = NULL,
        pubkey_holder = NULL,
        pubkey        = input$exportKey
      )

      ef
    })

    output$exportDownload <- shiny::downloadHandler(
      filename = function() {
        basename(encFile())
      },
      content = function(file) {
        on.exit(shiny::removeModal(), add = TRUE)
        file.copy(encFile(), file)
      }
    )


    ## UC
    output$exportFullDbOrTable <- shiny::renderUI({
      shiny::req(pubkey, eligible)
      if (length(pubkey()) == 0 | !eligible()) {
        NULL
      } else {
        shiny::radioButtons(
          session$ns("fullDb"),
          "",
          c("Database", "Enkelttabell"),
          selected = shiny::isolate(input$fullDb) %||% "Database",
          inline = TRUE
        )
      }
    })
    output$exportPidUI <- shiny::renderUI({
      shiny::req(eligible)
      teamMembers <- tryCatch(
        getGithub(
          "members",
          teamName,
          .token = Sys.getenv("GITHUB_PAT")
        ),
        error = function(e) {
          message("Error fetching team members from GitHub: ", e$message)
          c()
        }
      )
      if (!eligible()) {
        shiny::tagList(
          shiny::h4("Funksjon utilgjengelig"),
          shiny::p("Kontakt registeret")
        )
      } else if (length(teamMembers) == 0) {
        shiny::p(
          "Ingen team-medlemmer funnet. Sjekk om team ",
          shiny::strong(teamName), " finnes og inneholder medlemmer."
        )
      } else {
        shiny::selectInput(
          session$ns("exportPid"),
          label = shiny::tags$div(
            shiny::HTML(as.character(shiny::icon("user")), "Velg mottaker:")
          ),
          choices = teamMembers
        )
      }
    })
    output$exportKeyUI <- shiny::renderUI({
      shiny::req(pubkey, eligible)
      if (!eligible()) {
        NULL
      } else if (length(pubkey()) == 0) {
        shiny::p("No keys found!")
      } else {
        shiny::selectInput(
          session$ns("exportKey"),
          label = shiny::tags$div(
            shiny::HTML(as.character(shiny::icon("key")), "Velg n\u00f8kkel:")
          ),
          choices = selectListPubkey(pubkey())
        )
      }
    })
    output$exportCompressUI <- shiny::renderUI({
      shiny::req(pubkey, eligible)
      if (length(pubkey()) == 0 | !eligible()) {
        NULL
      } else {
        shiny::checkboxInput(
          session$ns("exportCompress"),
          "Komprimer eksport",
          value = TRUE
        )
      }
    })
    output$exportDownloadUI <- shiny::renderUI({
      shiny::req(pubkey, eligible)
      if (length(pubkey()) == 0 | !eligible()) {
        NULL
      } else {
        shiny::tagList(
          shiny::hr(),
          shiny::downloadButton(
            session$ns("exportDownload"),
            label = "Last ned!"
          )
        )
      }
    })

    shiny::observeEvent(input$fullDb, {
      if (input$fullDb == "Database") {
        output$exportTable <- shiny::renderUI({
          shiny::uiOutput(ns("dataTabNamesDb"))
        })
      } else {
        output$exportTable <- shiny::renderUI({
          shiny::tagList(
            shiny::uiOutput(ns("dataTabNamesEnkel")),
            shiny::uiOutput(ns("dateTimeCols")),
            shiny::uiOutput(ns("dateFilterUI")),
            shiny::uiOutput(ns("dataTabTypes"))
          )
        })
      }
    })

    meta <- shiny::reactive({
      describeRegistryDb(registryName = dbName())
    })

    output$dataTabNamesEnkel <- shiny::renderUI({
      tabs <- names(meta())
      shiny::selectInput(
        inputId = ns("dataTab"),
        label = "Velg tabell:",
        choices = tabs,
        selected = tabs[1]
      )
    })

    output$dataTabNamesDb <- shiny::renderUI({
      tabs <- names(meta())
      tabs_filtered <- tabs[!startsWith(tabs, "_")]
      shiny::selectizeInput(
        inputId = ns("dataTabDb"),
        label = "Velg tabell(er):",
        choices = tabs,
        selected = tabs_filtered,
        multiple = TRUE,
        options = list(
          placeholder = "Laster ned hele databasen"
        )
      )
    })

    output$dataTabTypes <- shiny::renderUI({
      shiny::req(input$dataTab)
      shiny::selectInput(
        inputId = ns("dataTabType"),
        label = "Velg format for tabell:",
        choices = c("RDS", "CSV"),
        selected = "RDS"
      )
    })


    output$dateTimeCols <- shiny::renderUI({
      query <- paste0("SELECT COLUMN_NAME
        FROM INFORMATION_SCHEMA.COLUMNS
        WHERE DATA_TYPE IN (
            'date',
            'datetime',
            'datetime2',
            'smalldatetime',
            'datetimeoffset'
        )
        AND TABLE_NAME = '", input$dataTab, "';")
      dateTimeCols <- loadRegData(registryName = dbName(), query)
      dateTimeCols <- c("Ingen datofilter", dateTimeCols$COLUMN_NAME)
      shiny::selectInput(ns("dateColSelect"), "Velg datofilter:", dateTimeCols)
    })

    output$dateFilterUI <- shiny::renderUI({
      shiny::req(input$dateColSelect)
      if (input$dateColSelect != "Ingen datofilter") {
        shiny::dateRangeInput(
          ns("dateRange"),
          "Velg datofilter:",
          start = as.Date(paste0(format(Sys.Date(), "%Y"), "-01-01")),
          end = Sys.Date()
        )
      }
    })

    downloadDataQuery <- shiny::reactive({
      shiny::req(input$dataTab)
      base_sql <- paste0("SELECT * FROM ", input$dataTab)

      # No filter selected
      if (is.null(input$dateColSelect) ||
            input$dateColSelect == "Ingen datofilter") {
        return(paste0(base_sql, ";"))
      }

      shiny::req(input$dateRange)
      shiny::req(!any(is.na(input$dateRange)))

      start <- input$dateRange[1]
      end   <- input$dateRange[2]

      paste0(
        base_sql,
        " WHERE ",
        input$dateColSelect,
        " >= '", start,
        "' AND ",
        input$dateColSelect,
        " < DATE_ADD('", end, "', INTERVAL 1 DAY);"
      )

    })

  })
}

#' Export module app
#'
#' Builds a minimal Shiny app containing the registry export module.
#'
#' @param dbName Character string defining the registry database name.
#'   Defaults to `"rapbase"`.
#'
#' @return A `shiny.appobj`.
#' @export
exportUCApp <- function(dbName = "rapbase") {
  ui <- shiny::fluidPage(
    exportUCInput("rapbaseExport")
  )
  server <- function(input, output, session) {
    exportUCServer("rapbaseExport", dbName)
  }

  shiny::shinyApp(ui, server)
}


#' Export guide module user interface
#'
#' Creates the HTML output element used by the export guide module.
#'
#' @param id Character string providing the Shiny module namespace.
#'
#' @return A Shiny HTML output element.
#' @export
#'
#' @examples
#' ui <- shiny::fluidPage(
#'   exportGuideUI("exportGuide")
#' )
exportGuideUI <- function(id) {
  shiny::htmlOutput(shiny::NS(id, "exportGuide"))
}

#' Export guide module server
#'
#' Renders the export guide for a database name resolved to a registry name.
#'
#' @param id Character string providing the Shiny module namespace.
#' @param dbName Character string providing the registry name key.
#'
#' @return A Shiny module server function.
#' @export
#'
#' @examples
#' server <- function(input, output, session) {
#'   exportGuideServer("exportGuide", "test")
#' }
exportGuideServer <- function(id, dbName) {
  shiny::moduleServer(id, function(input, output, session) {
    output$exportGuide <- shiny::renderUI({
      renderRmd(
        sourceFile = system.file("exportGuide.Rmd", package = "rapbase"),
        outputType = "html_fragment",
        params = list(dbName = getDbName(dbName))
      )
    })
  })
}

#' Export guide module server with reactive database name
#'
#' Renders the export guide using a reactive registry database name.
#'
#' @param id Character string providing the Shiny module namespace.
#' @param dbName Reactive value containing the registry database name.
#'
#' @return A Shiny module server function.
#' @export
exportGuideServer2 <- function(id, dbName) {
  shiny::moduleServer(id, function(input, output, session) {
    output$exportGuide <- shiny::renderUI({
      renderRmd(
        sourceFile = system.file("exportGuide.Rmd", package = "rapbase"),
        outputType = "html_fragment",
        params = list(dbName = dbName())
      )
    })
  })
}

#' Export guide app
#'
#' Builds a minimal Shiny app containing the export guide module.
#'
#' @return A `shiny.appobj`.
#' @export
exportGuideApp <- function() {
  ui <- shiny::fluidPage(
    exportGuideUI("exportGuide")
  )

  server <- function(input, output, session) {
    exportGuideServer("exportGuide", "test")
  }

  shiny::shinyApp(ui, server)
}


# helper functions

#' Format public keys for a Shiny select input
#'
#' Converts public keys to an abbreviated named list suitable for use as
#' choices in a Shiny select input.
#'
#' @param pubkey Character vector containing public keys.
#'
#' @return A named list of public keys. Returns an empty list if `pubkey` is
#'   not a character vector.
#' @export
selectListPubkey <- function(pubkey) {
  if (!is.character(pubkey)) return(list())
  listName <- substr(pubkey, nchar(pubkey) - 7, nchar(pubkey))
  listName <- paste0(substr(pubkey, 1, 8), "...", listName)
  names(pubkey) <- listName

  as.list(pubkey)
}

#' Export a registry database
#'
#' Creates a SQL dump of a registry database with optional exclusion of tables
#' and optional gzip compression.
#'
#' @param dbName Character string or registry name key identifying the database.
#' @param dropTabs Character vector containing table names to exclude from the
#'   dump. Defaults to `NULL`.
#' @param tableNames Character vector containing table names included in the
#'   export. Used for logging. Defaults to `""`.
#' @param compress Logical indicating whether the SQL dump should be compressed
#'   with gzip. Defaults to `FALSE`.
#' @param session Shiny session object used for export logging.
#'
#' @return Invisibly, the character path to the SQL or gzip-compressed SQL file.
#' @export
exportDb <- function(dbName, dropTabs = NULL,
                     tableNames = "", compress = FALSE, session) {
  if (!all(
    c("MYSQL_HOST", "MYSQL_USER", "MYSQL_PASSWORD") %in% names(Sys.getenv())
  )) {
    stop(paste0(
      "Could not export database because the environment ",
      "variables MYSQL_HOST, MYSQL_USER and/or MYSQL_PASSWORD ",
      "are not defined. Please check configuration."
    ))
  }
  if (!any(Sys.which(c("mariadb-dump", "mysqldump")) != "")) {
    stop("Neither mariadb-dump nor mysqldump was found in PATH.")
  }
  if (compress) {
    if (Sys.which("gzip") == "") {
      stop("gzip was not found in PATH.")
    }
  }

  db <- getDbName(dbName)
  f <- tempfile(pattern = db, fileext = ".sql")

  ignoreTabs <- if (!is.null(dropTabs) && length(dropTabs) > 0) {
    paste(sprintf("--ignore-table=%s.%s", db, dropTabs), collapse = " ")
  } else {
    ""
  }

  cmd_base <- paste0(
    if (Sys.which("mariadb-dump") != "") {
      "mariadb-dump --skip-ssl "
    } else {
      "mysqldump "
    },
    "--no-tablespaces --single-transaction --add-drop-database "
  )

  cmd <- sprintf(
    "%s -B -u %s -p'%s' -h %s %s %s > %s",
    cmd_base,
    Sys.getenv("MYSQL_USER"),
    Sys.getenv("MYSQL_PASSWORD"),
    Sys.getenv("MYSQL_HOST"),
    ignoreTabs, db, f
  )
  Sys.setenv(MARIADB_TLS_DISABLE_PEER_VERIFICATION = 1)
  invisible(system(cmd))

  if (compress) {
    inFile <- f
    f <- paste0(inFile, ".gz")
    cmd <- paste("gzip -f", inFile, ">", f)
    invisible(system(cmd))
  }

  repLogger(
    session,
    msg = paste(
      db,
      "Db dump created with tables",
      paste(tableNames, collapse = ", "),
      "."
    )
  )

  invisible(f)
}

#' Export query results to a file
#'
#' Executes a SQL query against a registry database and writes the resulting
#' data frame to a temporary RDS or CSV file.
#'
#' @param dbName Character string or registry name key identifying the
#'   database. If set to `"data"`, the database name is obtained from the
#'   `MYSQL_DB_DATA` environment variable.
#' @param tableName Character string with the name of the source table. Used
#'   for export logging. Defaults to `""`.
#' @param query Character string containing the SQL query used to retrieve the
#'   data to export.
#' @param format Character string specifying the export format. One of `"RDS"`
#'   or `"CSV"`. Defaults to `"RDS"`.
#' @param compress Logical indicating whether the export file should be
#'   gzip-compressed. Defaults to `FALSE`.
#' @param session Shiny session object used for export logging.
#'
#' @return Character string containing the path to the temporary RDS or CSV
#'   file. The file has a `.gz` extension when compression is enabled.
#' @export
queryToFile <- function(dbName,
                        tableName = "",
                        query,
                        format = "RDS",
                        compress = FALSE,
                        session) {

  db <- getDbName(dbName)

  ext <- switch(
    format,
    RDS = if (compress) ".rds.gz" else ".rds",
    CSV = if (compress) ".csv.gz" else ".csv"
  )

  f <- tempfile(fileext = ext)
  dat <- loadRegData(registryName = dbName, query = query)

  if (format == "RDS") {
    if (compress) {
      gz <- gzfile(f, open = "wb")
      on.exit(close(gz), add = TRUE)
      saveRDS(dat, gz)
    } else {
      saveRDS(dat, f)
    }
  }

  if (format == "CSV") {
    if (compress) {
      gz <- gzfile(f, open = "wt")
      on.exit(close(gz), add = TRUE)
      utils::write.csv2(dat, gz, row.names = FALSE, na = "")
    } else {
      utils::write.csv2(dat, f, row.names = FALSE, na = "")
    }
  }

  repLogger(
    session,
    msg = paste(db, "Db dump created from table", tableName, ".")
  )

  f
}
