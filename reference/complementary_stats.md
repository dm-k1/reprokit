# The complementary statistics of a test

What a paper can report beyond the APA set that
[`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
is able to use for this test: the additions its sufficient set needs
(the numbers listed under `missing` and `covered` in
[`coverage_table()`](https://dm-k1.github.io/reprokit/reference/coverage_table.md))
and its conventional extras (`extras` there). A quantity no check uses
is not listed, and neither is one the APA set already contains. The app
builds the "Complementary statistics" part of its form from this, so the
form and the tables cannot disagree.

## Usage

``` r
complementary_stats(handler, use = c("check", "appendix"))
```

## Arguments

- handler:

  A handler name from
  [`handlers()`](https://dm-k1.github.io/reprokit/reference/handlers.md).

- use:

  `"check"` (default) lists what
  [`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
  can use. `"appendix"` lists the extras `appendix(extra = )` can print
  for this test, whether or not a check uses them.

## Value

A data frame with one row per quantity, additions first, and columns

- `quantity`: the name
  [`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
  (or `appendix(extra = )`) takes;

- `label`: its name as
  [`coverage_table()`](https://dm-k1.github.io/reprokit/reference/coverage_table.md)
  shows it;

- `kind`: `"addition"` or `"extra"`;

- `values`: how many numbers it takes: `"one"`, `"per_condition"` (one
  per group, condition or category), `"per_term"` (one per coefficient,
  named) or `"per_model"` (one per regression of a mediation, named by
  its path);

- `note`: for an addition, why it helps; `NA` for an extra.

Zero rows when the test has none.

## Examples

``` r
complementary_stats("t_paired")
#>   quantity label     kind values
#> 1        r     r addition    one
#>                                                                               note
#> 1 the spread of the difference scores depends on how the two conditions correlate.
complementary_stats("lm_multiple")
#>   quantity             label  kind   values note
#> 1     beta standardized beta extra per_term <NA>
complementary_stats("t_independent", use = "appendix")
#>   quantity  label  kind values note
#> 1     eta2   eta2 extra    one <NA>
#> 2   omega2 omega2 extra    one <NA>
```
