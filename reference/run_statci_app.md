# Launch the interactive `statci` Shiny workbench

Builds
[`statci_app()`](https://marcusharrisphd.com/statci/reference/statci_app.md)
and, when `launch = TRUE`, launches it via
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html). Set
`launch = FALSE` to return the `"shiny.appobj"` without blocking.

## Usage

``` r
run_statci_app(launch.browser = interactive(), port = NULL, launch = TRUE, ...)
```

## Arguments

- launch.browser:

  Logical; open the application in a web browser? Defaults to
  [`interactive()`](https://rdrr.io/r/base/interactive.html).

- port:

  Optional integer TCP port passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

- launch:

  Logical; if `TRUE` (default), starts the Shiny server via
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html). If
  `FALSE`, returns the `"shiny.appobj"` without blocking.

- ...:

  Additional arguments forwarded to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) when
  `launch = TRUE`.

## Value

When `launch = FALSE`, returns the `"shiny.appobj"` object. Otherwise
returns the result of
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

## Examples

``` r
if (requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("bslib", quietly = TRUE)) {
  app <- run_statci_app(launch = FALSE)
  inherits(app, "shiny.appobj")
}
#> [1] TRUE
```
