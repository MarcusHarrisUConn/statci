# Generate a CI status badge for a `statci` verification report

Produces a crisp standalone SVG status badge (with zero external network
calls), a Shields.io badge URL, or a Markdown image snippet reflecting
the pass/warn/fail status of any `statci` report or audit object.

## Usage

``` r
statci_badge(report, format = c("markdown", "svg", "url"), label = "statci")
```

## Arguments

- report:

  A `statci_report`, `statci_lint`, or any `statci` audit object
  containing a `$status` field (`"pass"`, `"warn"`, `"fail"`), or a
  character scalar status string directly.

- format:

  Output format: `"markdown"` (default), `"svg"` (self-contained SVG
  markup), or `"url"` (Shields.io SVG URL).

- label:

  Left-hand badge label text (default `"statci"`). Strictly escaped
  against HTML/SVG injection.

## Value

A character scalar containing the Markdown badge, standalone SVG markup,
or badge URL.

## Examples

``` r
res <- stat_lint_text("set.seed(1)\nx <- rnorm(10)\n")
rep <- statci_report(lint = res)
statci_badge(rep, format = "markdown")
#> [1] "![statci: passing](https://img.shields.io/badge/statci-passing-16a34a.svg)"
statci_badge(rep, format = "url")
#> [1] "https://img.shields.io/badge/statci-passing-16a34a.svg"
svg <- statci_badge(rep, format = "svg", label = "statci audit")
grepl("^<svg ", svg)
#> [1] TRUE
```
