# Export guide module user interface

Creates the HTML output element used by the export guide module.

## Usage

``` r
exportGuideUI(id)
```

## Arguments

- id:

  Character string providing the Shiny module namespace.

## Value

A Shiny HTML output element.

## Examples

``` r
ui <- shiny::fluidPage(
  exportGuideUI("exportGuide")
)
```
