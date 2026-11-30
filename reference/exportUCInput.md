# Export module user interface

Creates the Shiny UI elements used to configure and download an
encrypted registry database or table export.

## Usage

``` r
exportUCInput(id)
```

## Arguments

- id:

  Character string providing the Shiny module namespace.

## Value

A \`shiny.tag.list\` containing the module UI elements.

## Examples

``` r
ui <- shiny::fluidPage(
  exportUCInput("export")
)
```
