# Launch the mcsimr Shiny workbench

Opens the point-and-click interface for designing, running, and
exporting simulation studies. The app needs the suggested packages shiny
and bslib.

## Usage

``` r
use_mcsimr_app(...)
```

## Arguments

- ...:

  Arguments passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html), such
  as `port` or `launch.browser`.

## Value

Called for its side effect of running the app. The function normally
does not return until the app is stopped; it then returns the value of
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html),
invisibly.

## Examples

``` r
if (interactive()) {
  use_mcsimr_app()
}
```
