# Run the reprokit app

Starts the reprokit app in your browser. The app is a front end to the
functions in this package. "Check Paper" checks whether numbers reported
in a paper are consistent with each other
([`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)).
"Publish data" helps an author who cannot share the raw data find the
summary numbers that make the analysis reproducible
([`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md)
and
[`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)),
from a CSV file, a model saved from R, a practice dataset or only the
reported numbers. "Help" has practice examples, how it works and
coverage. The app does no statistics of its own.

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
installation. Installing reprokit installs the packages it needs. A
browser version, with nothing to install, runs at
<https://dm-k1.github.io/reprokit/app/>; starting it takes about 1 to 2
minutes.

## Examples

``` r
if (interactive()) {
  run_app()
}
```
