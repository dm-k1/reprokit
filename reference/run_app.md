# Run the reprokit app

Starts the reprokit app in your browser. The app is a front end to the
functions in this package: one tab helps you share the analysis of data
you cannot share
([`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md)
and
[`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)),
another checks whether numbers reported in a paper are consistent with
each other
([`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)),
and a third offers practice cases. It does no statistics of its own.

## Usage

``` r
run_app(...)
```

## Arguments

- ...:

  Passed on to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html), for
  example `port` or `launch.browser`.

## Value

Does not return while the app runs; see
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

## Details

The app is installed with the package, in the `app` folder of the
installation.

## Examples

``` r
if (interactive()) {
  run_app()
}
```
