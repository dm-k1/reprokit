# Check reported statistics against each other

Takes the numbers a paper reports for an analysis and tests whether they
can all be right at once, given how precisely they were reported ("2.85"
means anything from 2.845 to 2.855). Where one input is missing but the
output is reported, it gives the range the missing input must lie in.

## Usage

``` r
check_reported(
  ...,
  test,
  variants = NULL,
  mu = 0,
  dims = NULL,
  p0 = NULL,
  effect = NULL,
  k = NULL
)
```

## Arguments

- ...:

  Reported numbers, named by quantity (see
  [`quantity_names()`](https://dm-k1.github.io/reprokit/reference/quantity_names.md)).
  Pass strings, so the decimals count: `t = "2.85"`, `p = "< .001"`,
  `df = "29"`. A quantity with one value per group or condition is a
  character vector (`m = c("5.1", "4.2")`). Integer-valued numbers are
  taken as exact.

  Each test accepts the quantities that apply to it, and no others. A
  name reprokit knows that does not apply to the test (`d` for a
  correlation, `r2` for a chi-squared test) is an input error that lists
  the names the test takes, and an unknown name is an error too. Besides
  the numbers of the APA set, the tests take the R squared family where
  it exists: `r2` and `adj_r2` for a correlation (`r2` is `r` squared),
  `eta2`, `r2` and `omega2` for the t tests, `eta2`, `r2` (identical to
  `eta2`) and `omega2` for a one-way ANOVA, `partial_eta2` and
  `partial_omega2` per effect for a factorial ANOVA, `r2`, `adj_r2` and
  the model `F` for a regression, and `r2` and `F` per model for a
  mediation. Where the convention behind a number is not stated in a
  paper (omega squared, a Cohen's d), a number that does not match is
  "not reproducible", never "inconsistent".

  For `"mediation"` (a simple, regression-based mediation, as in PROCESS
  model 4), a quantity with one value per path is a character vector
  named by path, `a` (X to M), `b` (M to Y), `c` (X to Y) and `c_prime`
  (X to Y with M held constant; `c'` is accepted): `b`, `se`, `t`, `p`,
  `df`, `ci_lower`, `ci_upper` and `beta` (for example
  `ci_lower = c(a = "26.50", b = "-0.05")`). The coefficient of a path
  is `b`, so `b = c(a = "46.16", b = "-0.03")` is the path a and the
  path b. `n` is a single string. The indirect effect is `indirect`; its
  bootstrap interval (`indirect_ci_lower`, `indirect_ci_upper`) is
  accepted but cannot be checked. When a, b and `indirect` are all
  reported, `indirect` is checked for coherence with a times b: it must
  lie in the product of the rounding intervals of a and b. This is
  arithmetic on the printed numbers and says nothing about significance;
  a bootstrap mean reported instead of the sample a times b is one
  possible reason for a mismatch. Two further arguments are read from
  `...` for a mediation: `indirect_type` (`"unstandardized"`,
  `"standardized"` or `"partially_standardized"`; a standardized
  indirect effect is only checked with `beta` for a and b, a partially
  standardized one is not evaluable) and `estimator` (`"sem"`, `"ml"` or
  `"lavaan"` for numbers from an ML/SEM fit, which are not evaluable as
  a regression).

  For `"lm"`, `"lm_simple"`, `"lm_moderation"` and `"mediation"`, the
  descriptives of the model are accepted too, and then every
  coefficient, its standard error, the standardized coefficient, the
  intercept, R squared, adjusted R squared, F and the model p (and the
  paths of a mediation) are recomputed from them. Give `n`; `m` and `sd`
  as vectors named by variable, the outcome included and named as the
  appendix prints it, `"mpg (outcome)"` (for a mediation `"wt (X)"`,
  `"hp (M)"` and `"mpg (Y)"`); and `r`, the correlations, as a matrix
  named by variable (only the lower triangle is read) or the lower
  triangle by rows (a vector, `c(r21, r31, r32)`, in the order of `m`).
  For a simple regression `r` is the one correlation. A moderation also
  needs the product term (named as in the model, `"wt:hp"`) among the
  variables, with its mean, SD and correlations; without it the
  coefficients and R squared stay `"unconfirmed"` and a note says so,
  while the checks among the reported results still apply. A range
  implied for a number from rounded descriptives is exact for one
  predictor, and for two predictors except the standard errors; with
  more it encloses the value (and is left out when the rounding is too
  coarse to bound it).

- test:

  The test the numbers come from, in the vocabulary of
  [`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md):
  `"student"`, `"welch"` (two independent groups; the name fixes the
  variant), `"one_sample"`, `"paired"`, `"pearson"`, `"oneway"`,
  `"factorial"`, `"chisq"`, `"gof"`, `"mediation"` and `"lm"` (a
  multiple regression; `"lm_simple"` and `"lm_moderation"` for a simple
  regression and a moderation analysis). It can be given by name or as
  the first unnamed argument. Any other value is refused with the list
  of valid ones.

- variants:

  Character vector restricting which variants to try (such as
  `"two.sided"`, `"0.95"` or `"welch"`), or `NULL` for all. Each value
  restricts only its own kind of variant (tail, confidence level, test,
  convention): `c("welch", "0.95")` fixes the test and the level. A kind
  that no value names keeps all its variants. The accepted values are
  the codes below; the printed output shows a readable label instead. A
  value the handler does not have is an error that lists the ones it
  has.

  - Tail: `"two.sided"`, `"less"`, `"greater"` (shown as two-sided,
    one-sided (less), one-sided (greater)).

  - Level: `"0.90"`, `"0.95"`, `"0.99"` (shown as 90%, 95%, 99%).

  - Test: `"student"`, `"welch"` (shown as Student's t, Welch's t).

  - SS type (factorial ANOVA, unbalanced designs): `"III"`, `"II"`,
    `"I"` (shown as type III, type II, type I).

  - Effect-size convention: `"pooled"` (Cohen's d, pooled SD),
    `"hedges_g"`, `"average"` (Cohen's d, root mean square of the SDs),
    `"glass_sd1"`, `"glass_sd2"` (Glass's delta), `"cohen"`, `"d_z"`,
    `"d_rm"`, `"d_av"`, `"g_av"`, `"eta2"` (eta squared), `"omega2"`
    (omega squared), `"partial_eta2"`, `"partial_omega2"` (factorial
    ANOVA). Which of them a handler has depends on the test. For the t
    tests, `"eta2"` and `"omega2"` are computed from t and df.

- mu:

  The test value the mean (or mean difference) is compared with, for
  tests whose t depends on it (`"one_sample"`, `"paired"`). A plain
  number, not a string (`mu = 20`, not `mu = "20"`), unlike the reported
  numbers. Default 0. A test without a test value errors on `mu` other
  than 0.

- dims:

  For `"chisq"`, `"gof"` and `"factorial"`, the table shape:
  `c(rows, columns)` for a test of independence, the number of
  categories for goodness of fit, the levels of each factor for a
  factorial design. Not needed when `n` is a matrix (its
  [`dim()`](https://rdrr.io/r/base/dim.html) is read before the counts
  are parsed). Without a shape `df` cannot be checked, because a flat
  vector of counts does not say whether 12 cells are 2 x 6 or 3 x 4.

- p0:

  For `"gof"`, the H0 proportions, one per category, summing to 1
  (within 1e-8). Without them the categories are taken as equally
  likely.

- effect:

  For `"factorial"`, the effect to check: `"A"` (the factor in the rows
  of the cell matrices), `"B"` (the columns) or `"AB"` (the
  interaction). A paper with three F tests gets three calls with the
  same cell descriptives.

- k:

  For the regression tests (`"lm"` and the like), the number of
  predictor columns (the model's df1), when F is not reported to say it.
  With `k`, `n` and `df2` are checked against each other (df2 = n -
  k - 1) and either gives the other; without it they are not, because k
  is never guessed from the number of coefficients reported (a paper may
  leave some out). A plain number.

## Value

A `reprokit_check` object: `$numbers` (a data frame with one row per
reported number: `quantity`; `reported`, as given; `status`, one of
`"inconsistent"` (either check fails), `"verified"` (it holds against
the descriptives: it is recomputed from `n`, `m`, `sd` or counts, never
through a correlation), `"coherent with the descriptives"` (it holds
against the descriptives, but the recomputation goes through a
correlation, so verifying it needs the raw data),
`"coherent with the results"` (it holds only against the other reported
results, or is an input of a relation that holds), `"not reproducible"`,
`"unconfirmed"` (it would be checked, but a number it needs was not
reported) or `"not checkable"`; `checked_against`, the relations of both
checks joined with "; "; and, for each of the two checks, `descriptives`
and `results`, the outcome (`"holds"`, `"fails"`, `"not reproducible"`,
`"unconfirmed"` or `NA`), `descriptives_against` and `results_against`,
the relations it was checked against joined with "; " (a relation that
runs through derived numbers reads
`"p_from_t (via t_from_descriptives)"`; an unconfirmed check names what
it lacks, `"t_from_descriptives (needs r)"`), and `descriptives_range`
and `results_range`, the range the check derives for the number as
`"lower to upper"`, taken over the variants that fit when it holds and
over all the variants of the failing relations when it fails, otherwise
`NA`), `$level` (coverage, 0 to 3), `$ceiling` (the highest level the
test reaches from summaries, as a sentence), `$missing` (what would
raise the level, and the range implied for it: one row per number that
raises the level on its own, and, when none does, one row with
`together = TRUE` whose `quantity` lists the smallest set that raises it
jointly, such as `"m, sd, r"`), `$variants` (a list with one data frame
per kind of variant the handler has, each of the variants tried and
whether they fit: `tail`, `level`, `test` (Student or Welch) and
`convention` (how an effect size was computed)), `$relations` (one row
per relation and variant, with its `layer`, `"descriptives"` or
`"results"`, and the `chain` of relations that derived its inputs;
`$variant` and `$kind` join the values and kinds of a relation that
varies over several with "+", and there is one column per kind, `tail`,
`level`, `test`, `convention`, holding the row's value or `NA`),
`$implied`, `$implied_inputs` (numbers derived from reported ones, such
as `n` from `df`) and `$checked` (whether any relation that can falsify
was compared with a reported number; without one there is no verdict).

The reported numbers come from one analysis, so they share one test and
one confidence level: a variant fits only if one choice per kind
explains every relation that can falsify. A CI whose bounds fit
different levels, or a t that fits only Student next to a CI that fits
only Welch, is inconsistent even though each relation holds on its own.

Some relations cannot falsify: how `d` was computed (pooled SD, average
SD, Glass) is rarely declared, so a `d` that no convention reproduces
gets the status `"not reproducible"`, never `"inconsistent"`, and
`$consistent` is not affected.

A reported number is only ever compared within what it can be: `r` lies
in -1 to 1, `sd` and `df` are not negative, `p` is in 0 to 1, `n` is a
whole number. A relation whose result is not finite for the reported
values (`"1.00"` for `r` gives an infinite t) is skipped, as if an input
were missing; it never counts as a failure.

When `n` is not reported but `df` is, `n` is derived from `df` for the
handlers where that is exact (a correlation, a paired or one-sample t):
it is used by the other relations, shown as `$implied_inputs`, and
counts for the coverage level, but `df` is never checked against it.

## Details

Every reported number gets two checks, shown separately.

- **From the descriptives.** The number is recomputed from the reported
  descriptives alone: `n`, `m`, `sd`, `r` and the sample sizes, per
  group or cell where there are several. The recomputation can run
  through intermediate numbers (p from the t and df that `n`, `m` and
  `sd` give), and those are always the values the descriptives give,
  never the t or df the paper reports. A reported number that is not a
  descriptive is never an input here.

- **Against the other reported results.** The number is compared with
  the other reported results through the relations that take at least
  one of them as an input: p from the reported t and df, d from the
  reported t and n, F from the reported R squared, t from b and its
  standard error, an indirect effect from a times b.

Which check a relation belongs to follows from its inputs; nothing is
declared per test. Each check is `"holds"`, `"fails"`,
`"not reproducible"` (a convention such as the one behind a Cohen's d
does not reproduce the number, which is a remark and not an accusation),
`"unconfirmed"` (it would apply, but a number it needs was not reported)
or `NA` (no relation reaches the number). A number that holds against
the descriptives is `"verified"`: recomputed from n, means, SDs or
counts. One that holds only against the other results is
`"coherent with the results"`: the reported numbers agree with each
other, but nothing recomputes it from the descriptives. One that holds
against the descriptives, but whose recomputation goes through a
correlation (the paired t and what depends on it, regression and
mediation coefficients), is `"coherent with the descriptives"`:
verifying it needs the raw data. A correlation itself can only be
coherent with the results. If either check fails the number is
`"inconsistent"`.

Each check also states the highest level its test can reach from
summaries, as `$ceiling`: `"verified"` for the independent and
one-sample t tests, ANOVA and chi-squared;
`"coherent with the descriptives"` for the paired t test, regression and
mediation; `"coherent with the results"` for the Pearson correlation.
Adding a correlation takes a number one step up that ladder; only the
raw data reach the top.

## Examples

``` r
check_reported("paired", n = "20", t = "2.85", df = "19", p = ".010")
#> The analysis is consistent with the reported statistics.
#> Level 1: internal coherence only (statistic, df, p and CI are checked against each other, not against the descriptives).
#> Highest level from summaries: coherent with the descriptives. Verifying needs the raw data.
#> Variants that fit: two-sided
#> 
#>  quantity reported                    status from descriptives against results
#>         n       20 coherent with the results             holds               -
#>         t     2.85 coherent with the results       unconfirmed           holds
#>        df       19                  verified             holds           holds
#>         p     .010 coherent with the results       unconfirmed           holds
#> 
#>  quantity                 descriptives_against results_against
#>         n                            df_from_n               -
#>         t t_from_descriptives (needs m, sd, r)        p_from_t
#>        df                            df_from_n        p_from_t
#>         p            p_from_t (needs m, sd, r)        p_from_t
#>  descriptives_range    results_range
#>                   -                -
#>                   -                -
#>            19 to 19                -
#>                   - 0.0101 to 0.0104
#> Also report m, sd and r (together, to level 3) to make this fully checkable.

# A 2 x 2 table: Yates' correction is a variant, V is a convention
check_reported("chisq", n = matrix(c("30", "10", "20", "40"), 2), chisq = "15.04",
               df = "1", p = ".0001", v = ".41")
#> The analysis is consistent with the reported statistics.
#> Level 3: the sufficient set is reported (the numbers contain everything needed to reproduce the analysis; that is not itself a check).
#> Highest level from summaries: verified
#> Tests that fit: Yates' continuity correction
#> Effect-size conventions that fit: none
#> 
#>  quantity       reported                    status from descriptives
#>         n 30, 10, 20, 40 coherent with the results             holds
#>     chisq          15.04                  verified             holds
#>        df              1                  verified             holds
#>         p          .0001                  verified             holds
#>         v            .41                  verified             holds
#>   against results
#>                 -
#>             holds
#>             holds
#>             holds
#>  not reproducible
#> 
#>  quantity
#>         n
#>     chisq
#>        df
#>         p
#>         v
#>                                                                                                                                                                       descriptives_against
#>  chisq_from_table; df_from_dims (via chisq_from_table); p_from_table; p_from_chisq (via chisq_from_table, df_from_dims); v_from_table; v_from_chisq (via chisq_from_table, n_total_from_n)
#>                                                                                                                                                                           chisq_from_table
#>                                                                                                                                                        df_from_dims (via chisq_from_table)
#>                                                                                                                            p_from_table; p_from_chisq (via chisq_from_table, df_from_dims)
#>                                                                                                                          v_from_table; v_from_chisq (via chisq_from_table, n_total_from_n)
#>                                   results_against descriptives_range
#>                                                 -                  -
#>                        df_from_dims; p_from_chisq   15.041 to 15.042
#>                        df_from_dims; p_from_chisq             1 to 1
#>                                      p_from_chisq 0.00010 to 0.00011
#>  no convention tried reproduces it (v_from_chisq)     0.408 to 0.409
#>       results_range
#>                   -
#>                   -
#>              1 to 1
#>  0.00010 to 0.00011
#>                   -

# A regression reports a number per coefficient: name them.
# A simple mediation (mpg ~ wt through hp): the paths, and the indirect effect
# checked for coherence with a times b
check_reported("mediation",
               b = c(a = "46.16", b = "-0.03", c = "-5.34", c_prime = "-3.88"),
               se = c(a = "9.63", b = "0.01", c = "0.56", c_prime = "0.63"),
               t = c(a = "4.80", b = "-3.52", c = "-9.56", c_prime = "-6.13"),
               n = "32", indirect = "-1.46")
#> The analysis is consistent with the reported statistics.
#> Level 1: internal coherence only (statistic, df, p and CI are checked against each other, not against the descriptives).
#> Highest level from summaries: coherent with the descriptives. Verifying needs the raw data.
#> 
#>    quantity reported                    status from descriptives
#>         b:a    46.16 coherent with the results                 -
#>         b:b    -0.03 coherent with the results                 -
#>         b:c    -5.34 coherent with the results                 -
#>   b:c_prime    -3.88 coherent with the results                 -
#>        se:a     9.63 coherent with the results                 -
#>        se:b     0.01 coherent with the results                 -
#>        se:c     0.56 coherent with the results                 -
#>  se:c_prime     0.63 coherent with the results                 -
#>         t:a     4.80 coherent with the results                 -
#>         t:b    -3.52 coherent with the results                 -
#>         t:c    -9.56 coherent with the results                 -
#>   t:c_prime    -6.13 coherent with the results                 -
#>           n       32             not checkable                 -
#>    indirect    -1.46 coherent with the results                 -
#>  against results
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#>                -
#>            holds
#> 
#>    quantity descriptives_against                 results_against
#>         b:a                    - t_from_b_se:a; indirect_from_ab
#>         b:b                    - t_from_b_se:b; indirect_from_ab
#>         b:c                    -                   t_from_b_se:c
#>   b:c_prime                    -             t_from_b_se:c_prime
#>        se:a                    -                   t_from_b_se:a
#>        se:b                    -                   t_from_b_se:b
#>        se:c                    -                   t_from_b_se:c
#>  se:c_prime                    -             t_from_b_se:c_prime
#>         t:a                    -                   t_from_b_se:a
#>         t:b                    -                   t_from_b_se:b
#>         t:c                    -                   t_from_b_se:c
#>   t:c_prime                    -             t_from_b_se:c_prime
#>    indirect                    -                indirect_from_ab
#>  descriptives_range    results_range
#>                   -                -
#>                   -                -
#>                   -                -
#>                   -                -
#>                   -                -
#>                   -                -
#>                   -                -
#>                   -                -
#>                   -   4.790 to 4.797
#>                   - -7.000 to -1.666
#>                   - -9.631 to -9.442
#>                   - -6.216 to -6.102
#>                   - -1.616 to -1.153
#> Also report m, sd and r_all (together, to level 3) to make this fully checkable.

# A regression reports a number per coefficient: name them.
check_reported("lm", b = c(wt = "-3.88", hp = "-0.03"), se = c(wt = "0.63", hp = "0.01"),
               t = c(wt = "-6.13", hp = "-3.52"), p = c(wt = "< .001", hp = ".001"),
               r2 = ".83", f = "69.21", df1 = "2", df2 = "29", n = "32")
#> The analysis is consistent with the reported statistics.
#> Level 1: internal coherence only (statistic, df, p and CI are checked against each other, not against the descriptives).
#> Highest level from summaries: coherent with the descriptives. Verifying needs the raw data.
#> Effect-size conventions that fit: R²
#> 
#>  quantity reported                    status from descriptives against results
#>      b:wt    -3.88 coherent with the results                 -           holds
#>      b:hp    -0.03 coherent with the results                 -           holds
#>     se:wt     0.63 coherent with the results                 -           holds
#>     se:hp     0.01 coherent with the results                 -           holds
#>      t:wt    -6.13 coherent with the results                 -           holds
#>      t:hp    -3.52 coherent with the results                 -           holds
#>      p:wt   < .001 coherent with the results                 -           holds
#>      p:hp     .001 coherent with the results                 -           holds
#>        r2      .83 coherent with the results                 -           holds
#>         f    69.21 coherent with the results                 -           holds
#>       df1        2 coherent with the results                 -           holds
#>       df2       29                  verified             holds           holds
#>         n       32 coherent with the results             holds               -
#> 
#>  quantity descriptives_against                     results_against
#>      b:wt                    -                      t_from_b_se:wt
#>      b:hp                    -                      t_from_b_se:hp
#>     se:wt                    -                      t_from_b_se:wt
#>     se:hp                    -                      t_from_b_se:hp
#>      t:wt                    -         t_from_b_se:wt; p_from_t:wt
#>      t:hp                    -         t_from_b_se:hp; p_from_t:hp
#>      p:wt                    -                         p_from_t:wt
#>      p:hp                    -                         p_from_t:hp
#>        r2                    -                           f_from_r2
#>         f                    -                           f_from_r2
#>       df1                    -                           f_from_r2
#>       df2           df2_from_n p_from_t:wt; p_from_t:hp; f_from_r2
#>         n           df2_from_n                                   -
#>  descriptives_range    results_range
#>                   -                -
#>                   -                -
#>                   -                -
#>                   -                -
#>                   - -6.216 to -6.102
#>                   - -7.000 to -1.666
#>                   - 0.0000 to 0.0001
#>                   - 0.0014 to 0.0015
#>                   -                -
#>                   - 68.357 to 73.379
#>                   -                -
#>            29 to 29                -
#>                   -                -
#> Also report m, sd and r_all (together, to level 3) to make this fully checkable.

# The same regression from its descriptives: the coefficients are recomputed
vars <- c("wt", "hp", "mpg (outcome)")
check_reported("lm", n = "32",
               m = c(wt = "3.22", hp = "146.69", "mpg (outcome)" = "20.09"),
               sd = c(wt = "0.98", hp = "68.56", "mpg (outcome)" = "6.03"),
               r = matrix(c("1", ".66", "-.87", ".66", "1", "-.78", "-.87", "-.78", "1"),
                          3, dimnames = list(vars, vars)),
               b = c(wt = "-3.88", hp = "-0.03"), se = c(wt = "0.63", hp = "0.01"),
               r2 = ".83")
#> The analysis is consistent with the reported statistics.
#> Level 3: the sufficient set is reported (the numbers contain everything needed to reproduce the analysis; that is not itself a check).
#> Highest level from summaries: coherent with the descriptives. Verifying needs the raw data.
#> 
#>         quantity reported                         status from descriptives
#>                n       32      coherent with the results             holds
#>             b:wt    -3.88 coherent with the descriptives             holds
#>             b:hp    -0.03 coherent with the descriptives             holds
#>            se:wt     0.63 coherent with the descriptives             holds
#>            se:hp     0.01 coherent with the descriptives             holds
#>               r2      .83 coherent with the descriptives             holds
#>             m:wt     3.22      coherent with the results             holds
#>             m:hp   146.69      coherent with the results             holds
#>     m:(response)    20.09      coherent with the results             holds
#>            sd:wt     0.98      coherent with the results             holds
#>            sd:hp    68.56      coherent with the results             holds
#>    sd:(response)     6.03      coherent with the results             holds
#>          r:wt|hp      .66      coherent with the results             holds
#>  r:wt|(response)     -.87      coherent with the results             holds
#>  r:hp|(response)     -.78      coherent with the results             holds
#>  against results
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#>                -
#> 
#>         quantity
#>                n
#>             b:wt
#>             b:hp
#>            se:wt
#>            se:hp
#>               r2
#>             m:wt
#>             m:hp
#>     m:(response)
#>            sd:wt
#>            sd:hp
#>    sd:(response)
#>          r:wt|hp
#>  r:wt|(response)
#>  r:hp|(response)
#>                                                                                        descriptives_against
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>                                                                                         b_from_moments:b:wt
#>                                                                                         b_from_moments:b:hp
#>                                                                                       se_from_moments:se:wt
#>                                                                                       se_from_moments:se:hp
#>                                                                                          r2_from_moments:r2
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>  b_from_moments:b:wt; b_from_moments:b:hp; se_from_moments:se:wt; se_from_moments:se:hp; r2_from_moments:r2
#>  results_against descriptives_range results_range
#>                -                  -             -
#>                -   -3.991 to -3.758             -
#>                -   -0.034 to -0.030             -
#>                -     0.202 to 0.871             -
#>                -     0.002 to 0.013             -
#>                -     0.819 to 0.845             -
#>                -                  -             -
#>                -                  -             -
#>                -                  -             -
#>                -                  -             -
#>                -                  -             -
#>                -                  -             -
#>                -                  -             -
#>                -                  -             -
#>                -                  -             -
#> 
#> Note: n and df2 are not checked against each other: that needs k, the number of predictor columns. Give `k` or report df1.
```
