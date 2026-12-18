# Server logic for staging module

Server logic for staging module

## Usage

``` r
mod_staging_server(
  id,
  stagingFunctions,
  user,
  registryName = Sys.getenv("SHINYPROXY_APPID"),
  dbTable = Sys.getenv("SHINYPROXY_APPID"),
  dbType = "mysql",
  testCronJobBtn = FALSE
)
```

## Arguments

- id:

  Character string module namespace

- stagingFunctions:

  Character vector with names of exported functions returning a finished
  data frame to stage

- user:

  Shiny user object used as owner of staging jobs

- registryName:

  Character string registry name used in staging database

- dbTable:

  Character string table name in staging database

- dbType:

  Character string database type, either "mysql" or "sqlite"

- testCronJobBtn:

  Logical, if TRUE a button to test running registered staging jobs is
  shown

## Value

A shiny app server object
