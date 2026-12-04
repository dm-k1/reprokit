# Changelog

## reprokit 0.1.0

First release (lifecycle: experimental). Not on CRAN; names and output
may change.

### Share: for authors who cannot share raw data

- `sufficient_stats(x, ..., threshold = 5)` says whether summary
  statistics make an analysis reproducible without the raw data, what to
  publish and what readers lose, and stores the summaries at full
  precision. It never errors on the verdict (`apa_suffices`,
  `apa_plus_suffices` or `summaries_insufficient`); the printed object
  narrates the verdict, what to publish, what readers lose and which
  group or cell a disclosure flag fired for. Only invalid input is an
  error of class `reprokit_impossible`.
- The verdict is a tier around the APA set. `apa_suffices`: the numbers
  APA style asks for determine the result. `apa_plus_suffices`: a few
  more numbers are needed, and the advice names each one, says why, and,
  where the APA numbers bound it, gives the range they imply (“r is
  implied between .60 and .64 by the APA numbers; reporting it makes the
  result exact”). Each handler declares these additions, and
  [`coverage_table()`](https://dm-k1.github.io/reprokit/reference/coverage_table.md)
  shows the tier per test. Simple regression is `apa_suffices` because r
  follows exactly from the standardized beta, sign(b) times the square
  root of R-squared, or t over the square root of t-squared plus df. A
  goodness-of-fit test needs the null proportions only when they are not
  equal. Every verdict ends by saying that sharing the raw data remains
  the standard. Synthetic data is not a verdict; the advice mentions it
  only, as outside reprokit, for analyses with no finite summaries.
- `sufficient_stats(test = "paired", n = "30", m = c("5.1", "4.6"), sd = c("1.2", "1.3"))`
  takes typed numbers as strings, with the same names, parsing and
  checks as
  [`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md),
  and returns a verdict and the additions (present, missing or implied
  with a range). It holds no summaries, so
  [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  refuses it.
- A correlation cannot be reproduced from summary statistics. The
  Pearson correlation now has the verdict `summaries_insufficient`: r is
  the result, and no simpler summary gives it back.
  [`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md)
  gives the verdict and advice,
  [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  refuses with the reason, and `check_reported("pearson", ...)` still
  checks r, t, p and the interval against each other
  (`coherent with the results` at most). `coherent` is split in two:
  `coherent with the descriptives` (it holds against the descriptives,
  but the recomputation goes through a correlation, so verifying it
  needs the raw data) and `coherent with the results` (it holds only
  against other reported results). A number that rests on a correlation
  (the paired t and everything built on it, regression and mediation
  coefficients) is now at most `coherent with the descriptives`, never
  `verified`. Numbers recomputed from n, means, SDs or counts stay
  `verified`. A level comes from the relations that output a number: a
  number that only agrees as an input (n, M, SD, r) is
  `coherent with the results`, and r is never above that. Each check
  states the highest level its test reaches from summaries (`$ceiling`,
  shown in the print), and the upgrade hint never offers a correlation
  as the route to `verified`. The appendices of the paired t, the
  regression family and mediation say that correlations are what APA
  does not ask for and summaries cannot replace.
- [`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
  ends with one line, “Also report … to make this fully checkable.”
- Appendix labels use the symbols APA style uses: eta squared, omega
  squared, partial eta squared, partial omega squared, R squared,
  adjusted R squared, beta (standardized) and d.
- What readers lose is stated by reprokit, from the test
  (`sufficient_stats(...)$lost`); it is not an argument.
- `appendix(x, ..., sharing_reason, choices = list())` writes a Markdown
  appendix: the numbers APA style asks for, the numbers it does not but
  the result needs, the analysis choices, the numbers a reader cannot
  check, why the data are not shared, what readers lose, and a
  disclosure check. Underneath, it reproduces the result from the stored
  statistics and refuses if it does not match the original analysis.
  `sharing_reason` is optional and reprokit never suggests one: without
  it
  [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  warns and the appendix says “Reason for not sharing the raw data: not
  stated by the author.”
- Model input.
  [`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md)
  and
  [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  accept an `lm`, `aov` or
  [`chisq.test()`](https://rdrr.io/r/stats/chisq.test.html) result, and
  a [`t.test()`](https://rdrr.io/r/stats/t.test.html) or
  [`cor.test()`](https://rdrr.io/r/stats/cor.test.html) result together
  with `data`. Choices recorded in a result (tails, confidence level,
  Student or Welch, test value, continuity correction, H0 proportions)
  are read from it and marked “read from the result”. A result that does
  not match its data is refused, and so is a `data.name` that cannot be
  mapped to the data (with a hint to the formula route). A formula with
  `data` and `test` still works for any covered test.
- `appendix(x, ..., extra = character())` adds a section of further
  numbers, computed from the stored summaries and formatted as APA asks:
  pass names, or `"all"`. The statistics conventionally reported for the
  test (eta squared and omega squared for an independent t test or
  one-way ANOVA, partial effect sizes for a factorial ANOVA, per-model R
  squared and F of a mediation, and standardized betas for a
  regression). Paired and one-sample t tests offer none, though
  [`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
  still checks any of these quantities. Invalid names are an input error
  that lists the valid extras; the default appendix is unchanged.
  [`coverage_table()`](https://dm-k1.github.io/reprokit/reference/coverage_table.md)
  has an `extras` column.
- Given a model or a test result,
  [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  prints the numbers the model itself holds
  ([`summary()`](https://rdrr.io/r/base/summary.html) of the `lm`, the
  `aov` table, the `htest` fields). Each is also recomputed from the
  stored summaries; a fit that differs by more than the round-trip
  tolerance is refused with `reprokit_impossible`.
- Mediation: `sufficient_stats(lm(M ~ X), lm(Y ~ X + M))` stores n, the
  means and the covariance of X, M and Y.
- Handlers
  ([`handlers()`](https://dm-k1.github.io/reprokit/reference/handlers.md)):
  `t_independent`, `t_one_sample`, `t_paired`, `cor_pearson`,
  `anova_oneway`, `anova_factorial`, `chisq_independence`, `chisq_gof`,
  `lm_simple`, `lm_multiple`, `lm_moderation`, `mediation_simple`, and a
  general `lm` handler that shares and reproduces but has no coverage
  row and no check route.
  - `anova_factorial` (two-factor between-subjects) stores n, mean and
    SD per cell. The pooled error term (equal variances) is listed as
    lost. The sums of squares type is a declared choice in unbalanced
    designs.
  - The chi-squared handlers store the counts; low expected counts are
    listed as lost, not checked.
  - `mediation_simple` lists the bootstrap CI of the indirect effect as
    lost, and gives the missing correlations of X, M and Y their own
    reason (the paths b and c’ depend on how X and M overlap).
- Disclosure check per test. The default threshold is 5 and applies to
  groups, cells, counts and factor levels; the general minimum n stays 2
  x threshold.
  - `chisq_independence` flags a cell and `chisq_gof` a category with 0
    \< count \< threshold. A count of 0 is not flagged: a zero can
    reveal an attribute of a whole group, but flagging it would also
    flag every sparse table.
  - `lm_multiple`, `lm_moderation` and the general `lm` flag every
    factor level with fewer than `threshold` rows in the fit, counted
    unweighted (rows with weight 0 are not in the fit). The check of 0/1
    columns and their pairwise tables stays.
  - `t_one_sample`, `t_paired` and `mediation_simple`, which have no
    groups or cells, say so, so the appendix always names what was
    checked (“sample size only (no groups or cells; no individual values
    stored)”).
  - A flag drops the verdict to `summaries_insufficient`. The check
    lowers the risk of identifying a participant; it is not a guarantee
    of anonymity.
- [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  checks itself at the precision it prints: the numbers go through
  [`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
  exactly as printed (block A at `digits`, block B at `digits_added`,
  extras at theirs). The result is kept on the appendix, in
  `attr(, "check")`, per number as verified, coherent with the
  descriptives, coherent with the results or not checkable (with the
  reason). If any number is inconsistent or not reproducible,
  [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  stops with an error of class `reprokit_error_roundtrip` that names the
  numbers and the failing relation; it points to the input first. A
  passing appendix says so and gives the runnable
  [`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
  call. `digits` and `digits_added` must be whole numbers of at least 1.
  The app shows the check as a completed step (“Checked with reprokit at
  the printed precision”) and shows the message in place of the download
  when it fails.

### Check: for readers of a paper

- Every reported number gets two checks, shown apart: from the
  descriptives (recomputed from n, M, SD and r alone, through chains
  such as p from the t the descriptives give) and against the other
  reported results. `$numbers` gains `descriptives`,
  `descriptives_against`, `descriptives_range`, `results`,
  `results_against` and `results_range`, `$relations` gains `layer` and
  `chain`, and the app shows the two as columns. A reported result is
  never an input to the check from the descriptives, so a p that fits
  the reported t and df but not the descriptives is now inconsistent.
  `status` combines the two: `inconsistent` if either fails, `verified`
  if a number is recomputed from per-variable summaries,
  `coherent with the descriptives` if that recomputation goes through a
  correlation, and `coherent with the results` if a check holds only
  against other reported results. Statuses that were `verified` through
  reported results alone are now `coherent with the results`.

- `check_reported(test, ...)` tests whether reported numbers are
  consistent with each other. `test` is one of `"student"`, `"welch"`,
  `"one_sample"`, `"paired"`, `"pearson"`, `"oneway"`, `"factorial"`,
  `"chisq"`, `"gof"`, `"mediation"`, `"lm"`, `"lm_simple"` or
  `"lm_moderation"`, given first or as `test =`. Numbers are given as
  strings, so their decimals define rounding intervals. The output gives
  a verdict, a coverage level (0 to 3), a status for each number, the
  analysis variants that fit, and the ranges implied for numbers that
  were not reported. An inconsistency never says which number is wrong.

- Each test accepts the quantities that apply to it. A known name that
  does not apply (`d` for a correlation) is an input error listing the
  names the test takes. The R squared family is cross-checked where it
  exists: Pearson `r2` and `adj_r2`, one-way `r2` (identical to `eta2`),
  `eta2`, `r2` and `omega2` from t and df, partial effect sizes in a
  factorial ANOVA, `adj_r2` in a regression, and per-model `r2` and `F`
  in a mediation. Student degrees of freedom are checked against the
  group sizes when the test is declared `"student"`, and the hint for a
  missing number no longer lists a relation another one already covers.

- Pearson: r is not reported as “not checkable” when it reaches p only
  through an unreported t (for example
  `check_reported("pearson", r = ".41", df = "28", p = ".024")`).

- Chi-squared: the table of counts (a matrix, or a vector for goodness
  of fit) and the reported chi-squared, df, p, N and Cramer’s V (Cohen’s
  w for goodness of fit). The table shape (`dims`) and the H0
  proportions (`p0`) are test arguments: df is checked only when the
  shape is known. Yates’ correction is a variant for a 2 x 2 table,
  shared by chi-squared and p; V and w are conventions that never make a
  report inconsistent, and a reported phi is compared by absolute value.
  An expected count of 0 is not evaluable.

- Test arguments: `mu`, `dims`, `p0`, `k`, `mediator`, and `effect`
  (`"A"`, `"B"` or `"AB"`) for factorial designs; a handler rejects one
  it does not declare.

- Factorial ANOVA: checked from the cell matrices. The sums of squares
  type (III, II,

  1.  is a variant shared by F, p and partial eta squared; a balanced
      design has none. Partial eta squared and partial omega squared are
      conventions. Exact F ranges are used for one-df effects and
      balanced main effects; other effects are checked for coherence
      only.

- One-way ANOVA: a negative omega squared (F \< 1) reported in the
  `eta2` slot is accepted; the `eta2` domain is \[-1, 1\], as for the
  factorial ANOVA.

- Regression (`"lm"`, `"lm_simple"`, `"lm_moderation"`): t = b / SE, p
  from t and the residual df, the CI at 90, 95 or 99 per cent, F from R
  squared with df1 and df2, p from F, and the n implied by df2 = n -
  k - 1. Per-term numbers are vectors named by term. k is a test
  argument or is read from df1; it is never guessed from the number of
  terms given, so without it n is not checkable. A simple regression
  adds R squared = r squared, t squared = F and r = b SD_x / SD_y.
  Adjusted R squared and beta are conventions that never make a report
  inconsistent.

- Mediation: the paths a, b, c and c’ are checked as regression
  coefficients (t from b and SE, p from t and df, with df = n - 2 or n -
  3). A reported CI of a path (`ci_lower`, `ci_upper`, named by path) is
  checked from b, SE, the path’s df and the level (90, 95 or 99 per
  cent); it is optional. The reported indirect effect is checked against
  the product of the rounding intervals of a and b; if it falls outside,
  the result says “not coherent” (a bootstrap mean can differ a little
  from the product). The indirect effect’s CI is not checkable, and no
  Sobel-type test is computed.

- [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  for the regression rows asks for the confidence level of the intervals
  and, for the three lm rows, the R squared convention (R squared or
  adjusted R squared):
  `choices = list(level = "0.95", convention = "r2")`. Mediation asks
  for the level only. Both appear in block C, “not declared” when not
  given.

### App

- Documentation: the README opens with how to start the app, in the
  browser or with
  [`run_app()`](https://dm-k1.github.io/reprokit/reference/run_app.md);
  the website has an App link.

- [`run_app()`](https://dm-k1.github.io/reprokit/reference/run_app.md)
  starts the reprokit Shiny app, which now ships inside the package (in
  `inst/app`). The app has a share tab, a check tab and practice cases,
  and calls only exported reprokit functions. shiny, bslib, commonmark,
  fontawesome, yaml and htmltools are imported, so one install runs it.

- The app also runs in the browser, with nothing to install, at
  <https://dm-k1.github.io/reprokit/app/> (shinylive; uploaded files
  stay on the user’s computer). A GitHub Actions workflow builds a
  WebAssembly copy of reprokit and publishes it with the app; reprokit
  itself is still not on CRAN or r-universe.

- In the app, the reason for not sharing is optional. Without one, the
  verdict and the appendix still come, and reprokit’s warning that no
  reason was stated is shown next to the download. The practice cases no
  longer fill in a reason, and the guide to judging a reason moved from
  the share form to the practice cards.

- In the app, the sums of squares menu for a factorial ANOVA starts at
  type III, labelled as reprokit’s default, with no “not declared”
  option.

- In the app, every one of the twelve tests has one practice dataset
  (fictional psychology studies, at least 20 per group or cell). Picking
  one presets its test and columns.

- In the app, a CSV file now works for simple regression, multiple
  regression and moderation: the app fits the linear model from the
  chosen columns and gives it to
  [`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md),
  as the saved-model route does.

- In the app, Publish data asks up front whether APA reporting suffices
  for the data, and shows the verdict as one step on a three-step
  ladder: the APA numbers suffice, the APA numbers plus a few more
  suffice, or no summary suffices.

- In the app, the Check form’s “Other numbers” rows are replaced by a
  “Complementary statistics” block for each test: labelled boxes, with a
  note, for the numbers beyond the APA set that the check can use (for a
  paired t-test, r; for a regression, the standardized betas). The list
  comes from the new exported
  [`complementary_stats()`](https://dm-k1.github.io/reprokit/reference/complementary_stats.md),
  which also gives the extras the appendix offers (`use = "appendix"`);
  the app no longer sends a quantity the test does not take.

### Coverage

- Independent-samples t-test (Student and Welch), paired-samples t-test,
  one-sample t-test, Pearson correlation, one-way and two-factor
  between-subjects ANOVA, chi-squared tests of independence and goodness
  of fit, simple, multiple and moderation regression, and simple
  mediation.
- [`coverage_table()`](https://dm-k1.github.io/reprokit/reference/coverage_table.md)
  lists, per test, what APA style asks to report, what the result needs,
  what is missing and why, what can be checked, and which choices must
  be declared. It is generated from the registry, and grouped and
  ordered as the app’s test menus are (Compare means, Relationships,
  Counts). The coverage row for simple mediation reads: checkable “a, b,
  c, c’ (b, SE, t, p, CI each)”, sufficient “n, M, SD and correlations
  of X, M, Y”, missing “the correlations of X, M, Y”.
- [`conventions()`](https://dm-k1.github.io/reprokit/reference/conventions.md)
  lists the effect-size conventions (`choices$convention`) and
  sums-of-squares types (`choices$ss_type`) each handler accepts, with
  the default and the appendix label. It reads the registry that
  [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  validates against.
- [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  uses type III when a factorial ANOVA’s SS type is not declared and
  says so: “type III (reprokit default, not stated by the author)”,
  because a fitted `aov` does not record it. Checking a paper still
  tries III, II and I. An undeclared effect-size convention of a one-way
  ANOVA is shown as not declared.

### Documentation

- New vignettes:
  [`vignette("reprokit")`](https://dm-k1.github.io/reprokit/articles/reprokit.md)
  (getting started),
  [`vignette("concepts")`](https://dm-k1.github.io/reprokit/articles/concepts.md)
  (terms) and
  [`vignette("validation")`](https://dm-k1.github.io/reprokit/articles/validation.md)
  (evidence). The validation vignette reads the committed results of the
  scripts in `inst/validation/results/`, each stamped with its seed, the
  package version and the date.
- The README is generated from `README.Rmd`, with the coverage table
  rendered from
  [`coverage_table()`](https://dm-k1.github.io/reprokit/reference/coverage_table.md).
- The package help page
  ([`?reprokit`](https://dm-k1.github.io/reprokit/reference/reprokit-package.md))
  gives an overview of both directions.

### check_reported() additions

- A “coherent” number now says which relation would verify it and what
  that needs (for example “t_from_descriptives would verify it (needs n,
  m, sd)”).
- With the test declared as Student, df is checked against n alone (df =
  n1 + n2 - 2); Welch is never held to it. d is cross-checked from t and
  n (not falsifying).
- eta squared (omega squared) of the t tests is checked from t and df; R
  squared of Pearson’s r from r; simple mediation checks R squared, F
  and p per model.
- For the regression family (`"lm_simple"`, `"lm"`, `"lm_moderation"`,
  `"mediation"`),
  [`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
  accepts `n`, the mean `m` and SD `sd` of every variable (the outcome
  as `"<response> (outcome)"`, a mediation’s variables as
  `"<name> (X)"`, `"(M)"`, `"(Y)"`) and the correlations `r` as a named
  matrix or a lower triangle. Every b, SE, beta, intercept, R squared,
  adjusted R squared, F and model p, and the mediation paths, is
  recomputed from them and checked against the descriptives. A
  moderation without the X:Z row leaves the coefficients and R squared
  “unconfirmed” (the internal checks still apply).
- The ranges behind that check are derived, not sampled: exact for one
  predictor, exact for two (the standard errors use a bound), a
  conservative bound for three or more, and “not evaluable” (the number
  is left unchecked) when the bound does not hold.
  `inst/validation/check-range-soundness.R` records that no range
  excluded a value the data could produce.
