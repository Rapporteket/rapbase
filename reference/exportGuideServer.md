# Export guide module server

Renders the export guide for a database name resolved to a registry
name.

## Usage

``` r
exportGuideServer(id, dbName)
```

## Arguments

- id:

  Character string providing the Shiny module namespace.

- dbName:

  Character string providing the registry name key.

## Value

A Shiny module server function.

## Examples

``` r
server <- function(input, output, session) {
  exportGuideServer("exportGuide", "test")
}
```
