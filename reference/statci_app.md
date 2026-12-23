# Build the interactive `statci` Shiny workbench application

Constructs a multi-tab `bslib` / `shiny` application for interactive AST
statistical linting (all 24 built-in rules + SARIF 2.1.0 export),
manuscript-to-code auditing, multiverse specification-curve robustness
analysis with adaptive Light/Dark visualization, and standalone HTML /
GitHub Actions CI report export.

## Usage

``` r
statci_app()
```

## Value

A `"shiny.appobj"` object created by
[`shiny::shinyApp()`](https://rdrr.io/pkg/shiny/man/shinyApp.html).

## Details

Requires the optional suggested packages `shiny` and `bslib`. Returns a
`shiny.appobj` without starting a blocking server, making it suitable
for testing, programmatic inspection, or deployment on Posit Connect /
Shiny Server.

## Examples

``` r
if (requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("bslib", quietly = TRUE)) {
  app <- statci_app()
  inherits(app, "shiny.appobj")
}
#> [1] TRUE
```
