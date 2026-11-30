# Export module server

Implements server logic for selecting a GitHub user and public key,
configuring a registry export, encrypting the export file, and providing
it as a Shiny download.

## Usage

``` r
exportUCServer(
  id,
  dbName,
  teamName = NULL,
  eligible = shiny::reactiveVal(TRUE)
)
```

## Arguments

- id:

  Character string providing the Shiny module namespace.

- dbName:

  Character string or reactive value defining the registry database
  name. If set to \`"data"\`, the database name is obtained from the
  \`MYSQL_DB_DATA\` environment variable.

- teamName:

  Character string defining the GitHub team containing users eligible to
  receive exports. Defaults to \`dbName\` when \`dbName\` is a character
  string.

- eligible:

  Logical or reactive logical defining whether export functionality is
  available. Defaults to \`shiny::reactiveVal(TRUE)\`.

## Value

A Shiny module server function.

## Examples

``` r
server <- function(input, output, session) {
  exportUCServer("export", dbName = "rapbase")
}
```
