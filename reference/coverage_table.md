# Coverage table generated from the handler registry

One row per registered test that has an APA design, generated from the
registry so it always matches what the package does. Missing, checkable
and the choices from relations are computed; only the reasons and extra
choices are declared by each handler.

## Usage

``` r
coverage_table()
```

## Value

A data frame of character columns, one row per test, grouped as the
app's menus are (Compare means, Relationships, Counts) and in the same
order:

- `group`: the kind of test;

- `test`: the analysis;

- `verdict`: the tier the analysis reaches, one of
  [`verdicts()`](https://dm-k1.github.io/reprokit/reference/verdicts.md):
  `apa_suffices` when the APA numbers determine every summary the
  analysis needs, `apa_plus_suffices` when a number beyond them is
  needed (the tier is computed from the additions each handler declares,
  not set per test). For the goodness-of-fit test the null proportions
  are an addition only when they are not equal, so the tier depends on
  the data; the table shows the stricter case, `apa_plus_suffices`.
  `summaries_insufficient` for the Pearson correlation, whose result is
  itself a summary that no simpler one gives back;

- `apa`: what APA style asks a paper to report;

- `sufficient`: the quantities that determine every reported result;

- `missing`: sufficient but not in APA, and not covered by an identity,
  each with its reason (these are the additions that make the verdict
  `apa_plus_suffices`);

- `covered`: sufficient but not in APA, yet determined by the APA
  numbers through an exact identity at printed precision, each with that
  identity;

- `checkable`: APA numbers the relations derive from `sufficient`;

- `not_checkable`: APA numbers they do not reach, each with its reason;

- `choices`: what the author must declare;

- `extras`: the further quantities `appendix(extra = )` can add, which
  the stored summaries determine.

An empty cell shows an em dash. Handlers without a design are left out.

## Examples

``` r
coverage_table()
#>            group                                            test
#> 1  Compare means     Independent-samples t-test (Student, Welch)
#> 2  Compare means                           Paired-samples t-test
#> 3  Compare means                               One-sample t-test
#> 4  Compare means                One-way ANOVA (between-subjects)
#> 5  Compare means Factorial ANOVA, two factors (between-subjects)
#> 6  Relationships                        Pearson correlation test
#> 7  Relationships                               Simple regression
#> 8  Relationships                             Multiple regression
#> 9  Relationships                                      Moderation
#> 10 Relationships                                Simple mediation
#> 11        Counts                Chi-squared test of independence
#> 12        Counts                     Chi-squared goodness of fit
#>                   verdict
#> 1            apa_suffices
#> 2       apa_plus_suffices
#> 3            apa_suffices
#> 4            apa_suffices
#> 5            apa_suffices
#> 6  summaries_insufficient
#> 7            apa_suffices
#> 8       apa_plus_suffices
#> 9       apa_plus_suffices
#> 10      apa_plus_suffices
#> 11           apa_suffices
#> 12      apa_plus_suffices
#>                                                                 apa
#> 1                           n, M, SD per condition, t, df, p, d, CI
#> 2                           n, M, SD per condition, t, df, p, d, CI
#> 3                                         n, M, SD, t, df, p, d, CI
#> 4                      n, M, SD per condition, F, df1, df2, p, eta2
#> 5              n, M, SD per condition, F, df1, df2, p, partial eta2
#> 6                               n, M, SD per variable, r, df, p, CI
#> 7  n, M, SD per variable, b, SE, t, p, CI, R², F, df1, df2, model p
#> 8  n, M, SD per variable, b, SE, t, p, CI, R², F, df1, df2, model p
#> 9  n, M, SD per variable, b, SE, t, p, CI, R², F, df1, df2, model p
#> 10           n, M, SD per variable, b, SE, t, p, CI, a·b and its CI
#> 11                        the contingency table, chisq, df, p, N, V
#> 12                             the observed counts, chisq, df, p, N
#>                                                  sufficient
#> 1                                    n, M, SD per condition
#> 2                                 n, M, SD per condition, r
#> 3                                                  n, M, SD
#> 4                                    n, M, SD per condition
#> 5                                    n, M, SD per condition
#> 6                                                      n, r
#> 7                                  n, M, SD per variable, r
#> 8                   n, M, SD per variable, the correlations
#> 9  n, M, SD per variable, the correlations, the X·Z moments
#> 10                     n, M, SD and correlations of X, M, Y
#> 11                                    the contingency table
#> 12                      the observed counts, H0 proportions
#>                                                                                                                             missing
#> 1                                                                                                                                 —
#> 2           r (the SD of the differences depends on the correlation between conditions; per-condition M and SD do not determine it)
#> 3                                                                                                                                 —
#> 4                                                                                                                                 —
#> 5                                                                                                                                 —
#> 6                                                                                                                                 —
#> 7                                                                                                                                 —
#> 8                                                              the correlations (coefficients depend on how the predictors overlap)
#> 9  the correlations (coefficients depend on how the predictors overlap); the X·Z moments (cannot be derived from X and Z summaries)
#> 10                                                                                                      the correlations of X, M, Y
#> 11                                                                                                                                —
#> 12                                              H0 proportions (the expected counts depend on them; not needed when they are equal)
#>                                           covered
#> 1                                               —
#> 2                                               —
#> 3                                               —
#> 4                                               —
#> 5                                               —
#> 6                                               —
#> 7  r (standardized β, sign(b)·√R², or t/√(t²+df))
#> 8                                               —
#> 9                                               —
#> 10                                              —
#> 11                                              —
#> 12                                              —
#>                                    checkable
#> 1                            t, df, p, d, CI
#> 2                            t, df, p, d, CI
#> 3                            t, df, p, d, CI
#> 4                       F, df1, df2, p, eta2
#> 5               F, df1, df2, p, partial eta2
#> 6                                  df, p, CI
#> 7  b, SE, t, p, CI, R², F, df1, df2, model p
#> 8  b, SE, t, p, CI, R², F, df1, df2, model p
#> 9  b, SE, t, p, CI, R², F, df1, df2, model p
#> 10        a, b, c, c′ (b, SE, t, p, CI each)
#> 11                        chisq, df, p, N, V
#> 12                           chisq, df, p, N
#>                                                                     not_checkable
#> 1                                                                               —
#> 2                                                                               —
#> 3                                                                               —
#> 4                                                                               —
#> 5                                                                               —
#> 6                                  M, SD per variable (r does not depend on them)
#> 7                                                                               —
#> 8                                                                               —
#> 9                                                                               —
#> 10 the CI of a·b (inferred by bootstrap, which resamples cases; summaries cannot)
#> 11                                                                              —
#> 12                                                                              —
#>                                                                                                                                                                                                                                                                                                                                     choices
#> 1          tails (two-sided, one-sided (less), one-sided (greater)); confidence level (90%, 95%, 99%); test (Student's t, Welch's t); effect-size convention (Cohen's d (pooled SD), Hedges' g, Cohen's d (root mean square of the SDs), Glass's Δ (SD of the first group), Glass's Δ (SD of the second group), eta squared, omega squared)
#> 2  tails (two-sided, one-sided (less), one-sided (greater)); confidence level (90%, 95%, 99%); effect-size convention (d_z (SD of the differences), d_rm (repeated measures), d_av (average SD), g_av (average SD, Hedges' correction), eta squared, omega squared); direction of the difference: first minus second in Pair(first, second)
#> 3                                                                                                                                          tails (two-sided, one-sided (less), one-sided (greater)); confidence level (90%, 95%, 99%); effect-size convention (Cohen's d, Hedges' g, eta squared, omega squared); test value mu (default 0)
#> 4                                                                                                                                                                                                                 effect-size convention (eta squared, omega squared); variance assumption: equal variances (classical F test, not Welch's)
#> 5                                                                                                                                                                                                           SS type for unbalanced designs (type III, type II, type I); effect-size convention (partial eta squared, partial omega squared)
#> 6                                                                                                                                                                                                                                                tails (two-sided, one-sided (less), one-sided (greater)); confidence level (90%, 95%, 99%)
#> 7                                                                                                                                                                                                                                                                confidence level (90%, 95%, 99%); effect-size convention (R², adjusted R²)
#> 8                                                                                                                                                                                                                                                 confidence level (90%, 95%, 99%); effect-size convention (R², adjusted R²); factor coding
#> 9                                                                                                                                                                                                                                             confidence level (90%, 95%, 99%); effect-size convention (R², adjusted R²); centering; coding
#> 10                                                                                                                                                                                                                                                                                                         confidence level (90%, 95%, 99%)
#> 11                                                                                                                                                                                                                                            test (Pearson chi-squared, Yates' continuity correction); effect-size convention (Cramér's V)
#> 12                                                                                                                                                                                                                                                                                                       effect-size convention (Cohen's w)
#>                          extras
#> 1                  eta2, omega2
#> 2                             —
#> 3                             —
#> 4                  eta2, omega2
#> 5  partial eta2, partial omega2
#> 6                             —
#> 7             standardized beta
#> 8             standardized beta
#> 9             standardized beta
#> 10                        R², F
#> 11                            —
#> 12                            —
```
