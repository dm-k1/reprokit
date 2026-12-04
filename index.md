# reprokit

reprokit is an R package and a Shiny app for results whose raw data
cannot be shared. As an author, you find out which summary statistics
let readers reproduce your analysis exactly. As a reader, you check
whether a paper’s reported numbers fit together, taking rounding into
account.

## Open the app

**In the browser, nothing to install:**
<https://dm-k1.github.io/reprokit/app/>. It runs R inside your browser
(webR), so a data file you open is never uploaded. Starting takes about
1–2 minutes, because R itself starts inside the browser; for regular
use, the local version below starts in seconds.

**On your computer:** reprokit is not on CRAN. Install it from GitHub,
which also installs shiny, bslib and the other packages the app needs,
then start the app:

``` r

# install.packages("remotes")
remotes::install_github("dm-k1/reprokit")
# or: install.packages("pak"); pak::pak("dm-k1/reprokit")

reprokit::run_app()
```

The app has three parts:

- **Check Paper**: you are reading a paper. Pick its test, type the
  numbers as printed, and see whether they fit together, how much could
  be checked and what is missing.
- **Publish data**: you cannot share your raw data. Open a CSV file, a
  model saved from R (`.rds`) or a practice dataset, or type only the
  reported numbers, and find out which summary numbers make your
  analysis reproducible. You get a verdict, what to publish, what
  readers lose and an appendix to paste into your paper, with optional
  further numbers.
- **Help**: practice examples (the first is the sample table from the
  APA Publication Manual, Table 7.8), how it works, results, words,
  coverage, APA and data safety.

The app does no statistics of its own; every number comes from the
package functions below.

Sharing raw data remains the standard.
[`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
records the reason you give for not sharing; without one, it says the
author did not state one, and reprokit never suggests a reason. reprokit
does not make withholding data easier to justify; it makes the minimum
you owe your readers explicit.

## Installation and documentation

reprokit needs R \>= 4.1. Its statistics use only base R (`stats`,
`utils`); the other imports are for the app. Install as above. The
website is <https://dm-k1.github.io/reprokit/>.

The vignettes are not built by default. To get them, install with:

``` r

remotes::install_github("dm-k1/reprokit", build_vignettes = TRUE)
# or
pak::pak("dm-k1/reprokit", dependencies = TRUE, build_vignettes = TRUE)
```

Then open them with
[`vignette("reprokit")`](https://dm-k1.github.io/reprokit/articles/reprokit.md),
or read them on the website.

## In R: author path, you cannot share the raw data

[`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md)
says whether summaries suffice. It never errors on the verdict, which is
one of:

- `apa_suffices`: the numbers APA style asks for determine the reported
  results exactly.
- `apa_plus_suffices`: a few numbers beyond APA style are needed (for
  the paired t-test, the correlation between conditions). The advice
  names each one, says why, and gives the range the APA numbers imply.
- `summaries_insufficient`: no summary suffices. Summaries cannot
  reproduce the analysis (a Pearson correlation: r cannot be computed
  from summaries, so it can only be reported), or the groups are so
  small that summaries are almost the data.

Every verdict says that sharing the raw data remains the standard (APA
Publication Manual section 1.14, Ethics Code 8.14). You can also get a
verdict from typed numbers alone, without a model or data:
`sufficient_stats(test = "paired", n = "30", m = c("5.1", "4.6"), sd = c("1.2", "1.3"))`.

The printed object narrates the verdict, what to publish, what readers
lose, and which group or cell a disclosure flag fired for. It stores the
statistics at full precision:

``` r

library(reprokit)

s <- sufficient_stats(extra ~ group, data = sleep, test = "welch")
s
#> <reprokit sufficient_stats>  analysis: independent-samples t-test  (input: formula)
#> Verdict: apa_suffices
#> Because: Summary statistics suffice: per-group n, mean and SD determine the reported results exactly.
#> The numbers APA style asks a paper to report suffice to reproduce this analysis exactly.
#> To publish: per-group n, mean and SD (appendix() writes this out).
#> Disclosure check: passed (group sizes, threshold 5).
#> What readers lose compared with the raw data:
#>   * checking the distribution and outliers within each group
#>   * nonparametric or robust alternatives
#> Statistics stored: n, mean, sd
#> Sharing the raw data remains the standard (APA Publication Manual section 1.14, Ethics Code 8.14).
```

[`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
writes the appendix for your paper (Markdown, ready to paste).
Underneath, it reproduces the result from the stored statistics and
refuses if it does not match your analysis. It then runs the numbers it
prints, exactly as printed, through
[`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md):
the appendix says it passed, with the call that repeats the check, and
stops with an error if something does not add up. `sharing_reason` is
optional:

``` r

appendix(s, choices = list(convention = "pooled"),
         sharing_reason = "Consent did not cover public sharing.")
```

``` R
#> ## Appendix: sufficient statistics for the independent-samples t-test
#> 
#> The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (§3.7) and for data that "allow readers to confirm the basic reported analyses" (§6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (§3.7). This is that appendix.
#> 
#> ### A. The numbers APA style asks for
#> 
#> |  | group 1 | group 2 |
#> | --- | --- | --- |
#> | n | 10 | 10 |
#> | M | 0.75 | 2.33 |
#> | SD | 1.79 | 2.00 |
#> 
#> | Result | Value |
#> | --- | --- |
#> | t(17.78) | −1.86 |
#> | p | .079 |
#> | d, Cohen's d (pooled SD) | −0.83 |
#> | 95% CI of the mean difference (group 1 − group 2) | [−3.37, 0.21] |
#> 
#> ### B. Numbers APA does not require that the result needs
#> 
#> None: the APA numbers in block A determine the result.
#> 
#> ### C. Analysis choices
#> 
#> | Choice | Answer |
#> | --- | --- |
#> | Tails | two-sided |
#> | Confidence level | 95% |
#> | Test | Welch's t |
#> | Effect-size convention | Cohen's d (pooled SD) (declaring it is a reprokit rule; APA does not require it) |
#> 
#> ### D. APA numbers a reader cannot check from these statistics
#> 
#> None: every number in block A follows from blocks A and B.
#> 
#> ### Check at the printed precision
#> 
#> These numbers passed reprokit's `check_reported()` at the precision printed above (6 verified, 0 coherent with the descriptives, 3 coherent with the results, 0 not checkable). The call below runs the same check on the printed values.
#> 
#> ```r
#> check_reported(
#>   test = "welch",
#>   n = c("10", "10"),
#>   m = structure(c("1" = "0.75", "2" = "2.33"), dim = 2L, dimnames = list(c("1", "2"))),
#>   sd = structure(c("1" = "1.79", "2" = "2.00"), dim = 2L, dimnames = list(c("1", "2"))),
#>   t = "−1.86",
#>   df = "17.78",
#>   p = ".079",
#>   d = c("1" = "−0.83"),
#>   ci_lower = "−3.37",
#>   ci_upper = "0.21",
#>   variants = c("two.sided", "0.95", "pooled", "welch")
#> )
#> ```
#> 
#> ### Raw data
#> 
#> Reason for not sharing the raw data: Consent did not cover public sharing.
#> 
#> **What readers lose compared with the raw data:**
#> 
#> - checking the distribution and outliers within each group
#> - nonparametric or robust alternatives
#> 
#> **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: group sizes. This lowers the risk of identifying a participant; it does not remove it.
```

Further numbers the appendix does not print by default (eta squared,
omega squared, R squared, standardized betas, and so on) are added with
`extra`: names, or `"all"`.

``` r

x <- strsplit(paste(appendix(s, choices = list(convention = "pooled"), extra = c("eta2", "omega2"),
                  sharing_reason = "Consent did not cover public sharing."), collapse = "\n"), "\n")[[1]]
cat(x[seq(grep("Additional numbers", x), grep("Check at the printed precision", x) - 1)], sep = "\n")
#> ### Additional numbers
#> 
#> Computed from the stored summaries at the author's request.
#> 
#> | Number | Value |
#> | --- | --- |
#> | η² | .16 |
#> | ω² | .11 |
```

### From your fitted result

You can pass the result you already have. A
[`t.test()`](https://rdrr.io/r/stats/t.test.html) or
[`cor.test()`](https://rdrr.io/r/stats/cor.test.html) result needs its
`data`; an `lm`, `aov` or
[`chisq.test()`](https://rdrr.io/r/stats/chisq.test.html) result does
not. The choices the result records (tails, confidence level, Student or
Welch, continuity correction) are read from it and marked as such.

``` r

sufficient_stats(t.test(extra ~ group, data = sleep), data = sleep)
#> <reprokit sufficient_stats>  analysis: independent-samples t-test  (input: t.test)
#> Verdict: apa_suffices
#> Because: Summary statistics suffice: per-group n, mean and SD determine the reported results exactly.
#> The numbers APA style asks a paper to report suffice to reproduce this analysis exactly.
#> To publish: per-group n, mean and SD (appendix() writes this out).
#> Disclosure check: passed (group sizes, threshold 5).
#> Choices read from the t.test result: test = Welch.
#> What readers lose compared with the raw data:
#>   * checking the distribution and outliers within each group
#>   * nonparametric or robust alternatives
#> Statistics stored: n, mean, sd
#> Sharing the raw data remains the standard (APA Publication Manual section 1.14, Ethics Code 8.14).
sufficient_stats(aov(weight ~ group, data = PlantGrowth))
#> <reprokit sufficient_stats>  analysis: one-way ANOVA  (input: aov)
#> Verdict: apa_suffices
#> Because: Summary statistics suffice: per-group n, mean and SD determine the reported results exactly.
#> The numbers APA style asks a paper to report suffice to reproduce this analysis exactly.
#> To publish: per-group n, mean and SD (appendix() writes this out).
#> Disclosure check: passed (group sizes, threshold 5).
#> What readers lose compared with the raw data:
#>   * checking the distribution and outliers within each group
#>   * checking equal variances beyond the group SDs
#>   * post-hoc comparisons that need the raw data or the error term of a model
#> Statistics stored: n, mean, sd
#> Sharing the raw data remains the standard (APA Publication Manual section 1.14, Ethics Code 8.14).
sufficient_stats(chisq.test(table(mtcars$am, mtcars$vs)))$verdict
#> [1] "apa_suffices"
```

For a mediation, give the two regressions:
`sufficient_stats(lm(M ~ X, data = d), lm(Y ~ X + M, data = d))`.

The appendix lists the numbers APA style asks for, any further numbers a
reader needs, the analysis choices you made (tails, confidence level,
which test, which effect-size convention), the numbers a reader cannot
check from these statistics, why the raw data are not shared, what
readers lose, and a disclosure check on small groups.

## In R: reader path, you are reading a paper

Pass the reported numbers as **strings**, so the decimals count:
`"2.85"` means anything from 2.845 to 2.855.

``` r

check_reported("welch",
               n = c("10", "10"), m = c("0.75", "2.33"), sd = c("1.79", "2.00"),
               t = "-1.86", df = "17.8", p = ".079")
#> The analysis is consistent with the reported statistics.
#> Level 3: the sufficient set is reported (the numbers contain everything needed to reproduce the analysis; that is not itself a check).
#> Highest level from summaries: verified
#> Variants that fit: two-sided
#> Tests that fit: Welch's t
#> 
#>  quantity   reported                    status from descriptives
#>         n     10, 10 coherent with the results             holds
#>         m 0.75, 2.33 coherent with the results             holds
#>        sd 1.79, 2.00 coherent with the results             holds
#>         t      -1.86                  verified             holds
#>        df       17.8                  verified             holds
#>         p       .079                  verified             holds
#>  against results
#>                -
#>                -
#>                -
#>            holds
#>            holds
#>            holds
#> 
#>  quantity
#>         n
#>         m
#>        sd
#>         t
#>        df
#>         p
#>                                                           descriptives_against
#>  df_from_n; t_from_descriptives; p_from_t (via t_from_descriptives, df_from_n)
#>             t_from_descriptives; p_from_t (via t_from_descriptives, df_from_n)
#>  df_from_n; t_from_descriptives; p_from_t (via t_from_descriptives, df_from_n)
#>                                                            t_from_descriptives
#>                                                                      df_from_n
#>                                  p_from_t (via t_from_descriptives, df_from_n)
#>  results_against descriptives_range    results_range
#>                -                  -                -
#>                -                  -                -
#>                -                  -                -
#>         p_from_t   -1.879 to -1.844                -
#>         p_from_t     17.76 to 17.81                -
#>         p_from_t   0.0768 to 0.0818 0.0787 to 0.0803
```

Reading the check output:

| Part | Meaning |
|----|----|
| First line | The numbers are consistent or inconsistent with each other. |
| Level 0 to 3 | How much could be checked: 0 nothing; 1 statistic, df and p against each other; 2 the statistic recomputed from the descriptives; 3 the whole sufficient set is reported. |
| `descriptives`, `results` | The two checks per number: recomputed from the descriptives (n, M, SD, r) alone, and against the other reported results. Each is `holds`, `fails`, `not reproducible`, `unconfirmed` or `NA`; the `*_against` and `*_range` columns say with what, and which values the others allow. |
| `verified` | The check from the descriptives holds for a number it recomputes from n, M, SD or counts (t, df, p of an independent t-test). Never a number that rests on a correlation. |
| `coherent with the descriptives` | The check from the descriptives holds, but the recomputation goes through a correlation (paired t, regression, mediation). Verifying it needs the raw data. |
| `coherent with the results` | A check holds, but the number is only an input to it, or it fits the other results without being recomputed from the descriptives. |
| Ceiling line | The highest level the test reaches from summaries: verified, coherent with the descriptives, or coherent with the results. |
| `inconsistent` | Either check fails, under every variant or under every joint choice of the analysis. |
| `not checkable` | No relation of this test reaches the number. |
| `unconfirmed` | The number’s relation could not be evaluated because another input is missing. |
| Missing numbers | If a number was not reported but the others constrain it, its implied range is shown. |

A set of numbers that cannot all be right is reported as inconsistent:

``` r

check_reported("paired", n = "20", t = "2.85", df = "19", p = ".050")
#> The analysis is inconsistent with the reported statistics.
#> Level 1: internal coherence only (statistic, df, p and CI are checked against each other, not against the descriptives).
#> Highest level from summaries: coherent with the descriptives. Verifying needs the raw data.
#> Variants that fit: none
#> 
#>  quantity reported                    status from descriptives against results
#>         n       20 coherent with the results             holds               -
#>         t     2.85              inconsistent       unconfirmed           fails
#>        df       19              inconsistent             holds           fails
#>         p     .050              inconsistent       unconfirmed           fails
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
#> 
#> An inconsistency shows the numbers cannot all be correct as reported, not which one is wrong or why.
#> Also report m, sd and r (together, to level 3) to make this fully checkable.
```

The R squared family is checked too: a Pearson correlation reported as
.40 for 32 cases, with an R squared of .30, cannot be right: R squared
is the square of the correlation.

``` r

check_reported("pearson", n = "32", r = "0.40", r2 = "0.30")$consistent
#> [1] FALSE
```

“Inconsistent” means the numbers cannot all be correct as reported. It
does not say which number is wrong, or why: a typo, a different test, a
different rounding or a real mistake all look the same.
[`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
names the test first: `"student"`, `"welch"`, `"one_sample"`,
`"paired"`, `"pearson"`, `"oneway"`, `"factorial"`, `"chisq"`, `"gof"`,
`"mediation"`, `"lm"`, `"lm_simple"` or `"lm_moderation"`.

## Documentation

The [reference](https://dm-k1.github.io/reprokit/reference/) and these
articles are on the website.

- [Get
  started](https://dm-k1.github.io/reprokit/articles/reprokit.html), or
  [`vignette("reprokit")`](https://dm-k1.github.io/reprokit/articles/reprokit.md):
  one worked example for authors and one for readers.
- [Concepts and
  terms](https://dm-k1.github.io/reprokit/articles/concepts.html), or
  [`vignette("concepts")`](https://dm-k1.github.io/reprokit/articles/concepts.md):
  what the terms mean.
- [Validation](https://dm-k1.github.io/reprokit/articles/validation.html),
  or
  [`vignette("validation")`](https://dm-k1.github.io/reprokit/articles/validation.md):
  the evidence behind the claims, and the scripts that produce it.

## What it covers

Version 0.1.0 covers, for share, check and appendix alike:

- chi-squared tests of independence and goodness of fit;
- one-sample, independent-samples (Student and Welch) and paired-samples
  t;
- one-way and factorial (two-factor) between-subjects ANOVA;
- simple, multiple and moderation regression, and simple mediation.

A Pearson correlation is checked only (r, t, p and the confidence
interval against each other): r cannot be computed from summary
statistics, so there is no appendix, and sharing a correlation means
sharing the raw data.

Everything else gets a verdict only: a verdict and advice, but no stored
statistics and no check (repeated-measures ANOVA, logistic and Poisson
regression, SEM, rank tests and Spearman, standalone effect sizes,
multilevel and mixed models, GEE).

[`coverage_table()`](https://dm-k1.github.io/reprokit/reference/coverage_table.md)
lists, for each test, the numbers APA style reports, the sufficient set,
what is missing from the APA set, what can be checked and what cannot
(with the reason), and the choices you have to declare. The table below
is generated from the handler registry when this README is built, so it
is the reference, not a copy:

| group | test | verdict | apa | sufficient | missing | covered | checkable | not_checkable | choices | extras |
|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|
| Compare means | Independent-samples t-test (Student, Welch) | apa_suffices | n, M, SD per condition, t, df, p, d, CI | n, M, SD per condition | — | — | t, df, p, d, CI | — | tails (two-sided, one-sided (less), one-sided (greater)); confidence level (90%, 95%, 99%); test (Student’s t, Welch’s t); effect-size convention (Cohen’s d (pooled SD), Hedges’ g, Cohen’s d (root mean square of the SDs), Glass’s Δ (SD of the first group), Glass’s Δ (SD of the second group), eta squared, omega squared) | eta2, omega2 |
| Compare means | Paired-samples t-test | apa_plus_suffices | n, M, SD per condition, t, df, p, d, CI | n, M, SD per condition, r | r (the SD of the differences depends on the correlation between conditions; per-condition M and SD do not determine it) | — | t, df, p, d, CI | — | tails (two-sided, one-sided (less), one-sided (greater)); confidence level (90%, 95%, 99%); effect-size convention (d_z (SD of the differences), d_rm (repeated measures), d_av (average SD), g_av (average SD, Hedges’ correction), eta squared, omega squared); direction of the difference: first minus second in Pair(first, second) | — |
| Compare means | One-sample t-test | apa_suffices | n, M, SD, t, df, p, d, CI | n, M, SD | — | — | t, df, p, d, CI | — | tails (two-sided, one-sided (less), one-sided (greater)); confidence level (90%, 95%, 99%); effect-size convention (Cohen’s d, Hedges’ g, eta squared, omega squared); test value mu (default 0) | — |
| Compare means | One-way ANOVA (between-subjects) | apa_suffices | n, M, SD per condition, F, df1, df2, p, eta2 | n, M, SD per condition | — | — | F, df1, df2, p, eta2 | — | effect-size convention (eta squared, omega squared); variance assumption: equal variances (classical F test, not Welch’s) | eta2, omega2 |
| Compare means | Factorial ANOVA, two factors (between-subjects) | apa_suffices | n, M, SD per condition, F, df1, df2, p, partial eta2 | n, M, SD per condition | — | — | F, df1, df2, p, partial eta2 | — | SS type for unbalanced designs (type III, type II, type I); effect-size convention (partial eta squared, partial omega squared) | partial eta2, partial omega2 |
| Relationships | Pearson correlation test | summaries_insufficient | n, M, SD per variable, r, df, p, CI | n, r | — | — | df, p, CI | M, SD per variable (r does not depend on them) | tails (two-sided, one-sided (less), one-sided (greater)); confidence level (90%, 95%, 99%) | — |
| Relationships | Simple regression | apa_suffices | n, M, SD per variable, b, SE, t, p, CI, R², F, df1, df2, model p | n, M, SD per variable, r | — | r (standardized β, sign(b)·√R², or t/√(t²+df)) | b, SE, t, p, CI, R², F, df1, df2, model p | — | confidence level (90%, 95%, 99%); effect-size convention (R², adjusted R²) | standardized beta |
| Relationships | Multiple regression | apa_plus_suffices | n, M, SD per variable, b, SE, t, p, CI, R², F, df1, df2, model p | n, M, SD per variable, the correlations | the correlations (coefficients depend on how the predictors overlap) | — | b, SE, t, p, CI, R², F, df1, df2, model p | — | confidence level (90%, 95%, 99%); effect-size convention (R², adjusted R²); factor coding | standardized beta |
| Relationships | Moderation | apa_plus_suffices | n, M, SD per variable, b, SE, t, p, CI, R², F, df1, df2, model p | n, M, SD per variable, the correlations, the X·Z moments | the correlations (coefficients depend on how the predictors overlap); the X·Z moments (cannot be derived from X and Z summaries) | — | b, SE, t, p, CI, R², F, df1, df2, model p | — | confidence level (90%, 95%, 99%); effect-size convention (R², adjusted R²); centering; coding | standardized beta |
| Relationships | Simple mediation | apa_plus_suffices | n, M, SD per variable, b, SE, t, p, CI, a·b and its CI | n, M, SD and correlations of X, M, Y | the correlations of X, M, Y | — | a, b, c, c′ (b, SE, t, p, CI each) | the CI of a·b (inferred by bootstrap, which resamples cases; summaries cannot) | confidence level (90%, 95%, 99%) | R², F |
| Counts | Chi-squared test of independence | apa_suffices | the contingency table, chisq, df, p, N, V | the contingency table | — | — | chisq, df, p, N, V | — | test (Pearson chi-squared, Yates’ continuity correction); effect-size convention (Cramér’s V) | — |
| Counts | Chi-squared goodness of fit | apa_plus_suffices | the observed counts, chisq, df, p, N | the observed counts, H0 proportions | H0 proportions (the expected counts depend on them; not needed when they are equal) | — | chisq, df, p, N | — | effect-size convention (Cohen’s w) | — |

A one-way ANOVA is checked with `check_reported("oneway", ...)` (note
the lowercase `f` for the statistic): per-group n, mean and SD, plus F,
both df, eta squared and p.

``` r

check_reported("oneway", n = c("10", "10", "10"), m = c("5.03", "4.66", "5.53"),
               sd = c("0.58", "0.79", "0.44"),
               f = "4.85", df1 = "2", df2 = "27", eta2 = "0.26", p = ".016")
#> The analysis is consistent with the reported statistics.
#> Level 3: the sufficient set is reported (the numbers contain everything needed to reproduce the analysis; that is not itself a check).
#> Highest level from summaries: verified
#> Effect-size conventions that fit: eta squared
#> 
#>  quantity         reported                    status from descriptives
#>         n       10, 10, 10 coherent with the results             holds
#>         m 5.03, 4.66, 5.53 coherent with the results             holds
#>        sd 0.58, 0.79, 0.44 coherent with the results             holds
#>         f             4.85                  verified             holds
#>       df1                2                  verified             holds
#>       df2               27                  verified             holds
#>      eta2             0.26                  verified             holds
#>         p             .016                  verified             holds
#>  against results
#>                -
#>                -
#>                -
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#> 
#>  quantity
#>         n
#>         m
#>        sd
#>         f
#>       df1
#>       df2
#>      eta2
#>         p
#>                                                                                                                                                    descriptives_against
#>  df1_from_n; df2_from_n; f_from_descriptives; p_from_f (via f_from_descriptives, df1_from_n, df2_from_n); eta2_from_f (via f_from_descriptives, df1_from_n, df2_from_n)
#>                          f_from_descriptives; p_from_f (via f_from_descriptives, df1_from_n, df2_from_n); eta2_from_f (via f_from_descriptives, df1_from_n, df2_from_n)
#>                          f_from_descriptives; p_from_f (via f_from_descriptives, df1_from_n, df2_from_n); eta2_from_f (via f_from_descriptives, df1_from_n, df2_from_n)
#>                                                                                                                                                     f_from_descriptives
#>                                                                                                                                                              df1_from_n
#>                                                                                                                                                              df2_from_n
#>                                                                                                           eta2_from_f (via f_from_descriptives, df1_from_n, df2_from_n)
#>                                                                                                              p_from_f (via f_from_descriptives, df1_from_n, df2_from_n)
#>        results_against descriptives_range    results_range
#>                      -                  -                -
#>                      -                  -                -
#>                      -                  -                -
#>  p_from_f; eta2_from_f     4.762 to 5.156                -
#>  p_from_f; eta2_from_f             2 to 2                -
#>  p_from_f; eta2_from_f           27 to 27                -
#>            eta2_from_f     0.260 to 0.277   0.264 to 0.265
#>               p_from_f   0.0126 to 0.0170 0.0158 to 0.0160
```

A two-factor between-subjects ANOVA is checked with
`check_reported("factorial", ...)`, one effect at a time: pass the cell
n, M and SD as a x b matrices (rows are the levels of A, columns the
levels of B) and name the `effect` (`"A"`, `"B"` or `"AB"`). In an
unbalanced design the sums of squares type (III, II or I) is a choice
the report must settle; the output lists the types that fit. Partial eta
squared and partial omega squared are conventions.

``` r

cells <- matrix(rep("10", 4), 2)
check_reported("factorial", n = cells, m = matrix(c("4.10", "5.20", "4.80", "7.40"), 2),
               sd = matrix(rep("1.50", 4), 2), effect = "A",
               f = "15.21", df1 = "1", df2 = "36", p = "< .001", eta2 = ".30")
#> The analysis is consistent with the reported statistics.
#> Level 3: the sufficient set is reported (the numbers contain everything needed to reproduce the analysis; that is not itself a check).
#> Highest level from summaries: verified
#> Effect-size conventions that fit: partial eta squared
#> 
#>  quantity               reported                    status from descriptives
#>         n         10, 10, 10, 10 coherent with the results             holds
#>         m 4.10, 5.20, 4.80, 7.40 coherent with the results             holds
#>        sd 1.50, 1.50, 1.50, 1.50 coherent with the results             holds
#>         f                  15.21                  verified             holds
#>       df1                      1                  verified             holds
#>       df2                     36                  verified             holds
#>         p                 < .001                  verified             holds
#>      eta2                    .30                  verified             holds
#>  against results
#>                -
#>                -
#>                -
#>            holds
#>            holds
#>            holds
#>            holds
#>            holds
#> 
#>  quantity
#>         n
#>         m
#>        sd
#>         f
#>       df1
#>       df2
#>         p
#>      eta2
#>                                                                                                                                                                                                            descriptives_against
#>  df2_from_n; f_from_descriptives; p_from_descriptives; df1_from_dims (via f_from_descriptives); p_from_f (via f_from_descriptives, df1_from_dims, df2_from_n); eta2_from_f (via f_from_descriptives, df1_from_dims, df2_from_n)
#>              f_from_descriptives; p_from_descriptives; df1_from_dims (via f_from_descriptives); p_from_f (via f_from_descriptives, df1_from_dims, df2_from_n); eta2_from_f (via f_from_descriptives, df1_from_dims, df2_from_n)
#>              f_from_descriptives; p_from_descriptives; df1_from_dims (via f_from_descriptives); p_from_f (via f_from_descriptives, df1_from_dims, df2_from_n); eta2_from_f (via f_from_descriptives, df1_from_dims, df2_from_n)
#>                                                                                                                                                                                                             f_from_descriptives
#>                                                                                                                                                                                         df1_from_dims (via f_from_descriptives)
#>                                                                                                                                                                                                                      df2_from_n
#>                                                                                                                                              p_from_descriptives; p_from_f (via f_from_descriptives, df1_from_dims, df2_from_n)
#>                                                                                                                                                                eta2_from_f (via f_from_descriptives, df1_from_dims, df2_from_n)
#>                       results_against descriptives_range    results_range
#>                                     -                  -                -
#>                                     -                  -                -
#>                                     -                  -                -
#>  df1_from_dims; p_from_f; eta2_from_f   14.947 to 15.480                -
#>  df1_from_dims; p_from_f; eta2_from_f             1 to 1           1 to 1
#>                 p_from_f; eta2_from_f           36 to 36                -
#>                              p_from_f   0.0003 to 0.0005 0.0004 to 0.0005
#>                           eta2_from_f     0.293 to 0.301   0.296 to 0.298
#> 
#> Note: Effect checked: A (the factor in the rows of the cell matrices).
```

A chi-squared test is checked with `check_reported("chisq", ...)`
(`"gof"` for goodness of fit): pass the table as a matrix (a vector for
goodness of fit) and the reported numbers. Yates’ correction is a
variant, Cramer’s V a convention.

``` r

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
```

A regression is checked with `check_reported("lm", ...)`, with one named
value per term; use `"lm_simple"` or `"lm_moderation"` for those rows.
Simple mediation is checked with `check_reported("mediation", ...)`,
which checks the paths a, b, c and c’ and the indirect effect against
the product of the a and b rounding intervals. It says “not coherent” if
they cannot co-occur (a bootstrap mean can differ a little); the
indirect effect’s interval is not checkable.

``` r

check_reported("lm", b = c(wt = "-3.19", hp = "-0.04"), se = c(wt = "0.64", hp = "0.01"),
               t = c(wt = "-5.00", hp = "-3.67"), df2 = "29", k = 2)
#> The analysis is consistent with the reported statistics.
#> Level 1: internal coherence only (statistic, df, p and CI are checked against each other, not against the descriptives).
#> Highest level from summaries: verified
#> 
#>  quantity reported                    status from descriptives against results
#>      b:wt    -3.19 coherent with the results                 -           holds
#>      b:hp    -0.04 coherent with the results                 -           holds
#>     se:wt     0.64 coherent with the results                 -           holds
#>     se:hp     0.01 coherent with the results                 -           holds
#>      t:wt    -5.00 coherent with the results                 -           holds
#>      t:hp    -3.67 coherent with the results                 -           holds
#>       df2       29             not checkable                 -               -
#> 
#>  quantity descriptives_against results_against descriptives_range
#>      b:wt                    -  t_from_b_se:wt                  -
#>      b:hp                    -  t_from_b_se:hp                  -
#>     se:wt                    -  t_from_b_se:wt                  -
#>     se:hp                    -  t_from_b_se:hp                  -
#>      t:wt                    -  t_from_b_se:wt                  -
#>      t:hp                    -  t_from_b_se:hp                  -
#>     results_range
#>                 -
#>                 -
#>                 -
#>                 -
#>  -5.032 to -4.937
#>  -9.000 to -2.333
#> 
#> Derived from the reported numbers: n = 32 (from df2).
#> Also report m, sd and r_all (together, to level 3) to make this fully checkable.
```

For a regression, a moderation or a mediation you can also give the
descriptives the appendix prints: `n`, the mean `m` and SD `sd` of every
variable (the outcome as `"<response> (outcome)"`, a mediation’s
variables as `"<name> (X)"`, `"(M)"` and `"(Y)"`) and the correlations
`r` as a named matrix or its lower triangle. Every b, SE, beta, R
squared, F and model p, and the mediation paths, is then recomputed from
them, and the check says “coherent with the descriptives” or “not
consistent”: a number that rests on a correlation is never “verified”,
because only the raw data can verify it. The ranges are derived, not
sampled: exact for one or two predictors (with two, the standard errors
use a bound), a conservative bound for more, and “not evaluable” (the
number is left unchecked) when the bound does not hold.

``` r

vars <- c("wt", "hp", "mpg (outcome)")
r <- matrix(c("1.00", "0.66", "-0.87", "0.66", "1.00", "-0.78", "-0.87", "-0.78", "1.00"), 3,
            dimnames = list(vars, vars))
res <- check_reported("lm", n = "32",
                      m = c(wt = "3.22", hp = "146.69", "mpg (outcome)" = "20.09"),
                      sd = c(wt = "0.98", hp = "68.56", "mpg (outcome)" = "6.03"),
                      r = r, b = c(wt = "-3.88", hp = "-0.03"), se = c(wt = "0.63", hp = "0.01"),
                      r2 = ".83", f = "69.21", df1 = "2", df2 = "29")
print(res$numbers[c("quantity", "reported", "status")], row.names = FALSE)
#>         quantity reported                         status
#>                n       32 coherent with the descriptives
#>             b:wt    -3.88 coherent with the descriptives
#>             b:hp    -0.03 coherent with the descriptives
#>            se:wt     0.63 coherent with the descriptives
#>            se:hp     0.01 coherent with the descriptives
#>               r2      .83 coherent with the descriptives
#>                f    69.21 coherent with the descriptives
#>              df1        2      coherent with the results
#>              df2       29                       verified
#>             m:wt     3.22 coherent with the descriptives
#>             m:hp   146.69 coherent with the descriptives
#>     m:(response)    20.09 coherent with the descriptives
#>            sd:wt     0.98 coherent with the descriptives
#>            sd:hp    68.56 coherent with the descriptives
#>    sd:(response)     6.03 coherent with the descriptives
#>          r:wt|hp     0.66 coherent with the descriptives
#>  r:wt|(response)    -0.87 coherent with the descriptives
#>  r:hp|(response)    -0.78 coherent with the descriptives
```

## Status and limits

reprokit is version 0.1.0, the first release, with lifecycle
“experimental”: function names and output may still change. In this
version:

- It checks whether reported numbers agree with each other. It does not
  check whether the analysis was appropriate, whether the data are
  plausible, or which number is wrong.
- It cannot replace the raw data. For analyses where summaries do not
  suffice, or that are outside the list above,
  [`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md)
  says so (`summaries_insufficient`) and lists the alternatives;
  [`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
  refuses.
- The disclosure check flags groups, cells, categories and factor levels
  with fewer than 5 cases (the default `threshold`). It lowers the risk
  of identifying a participant; it never removes it, and passing it is
  not a guarantee of anonymity.
- The evidence for the claims is in `inst/validation/`; each script
  writes its result to `inst/validation/results/`, and
  [`vignette("validation")`](https://dm-k1.github.io/reprokit/articles/validation.md)
  shows them.

## Reporting bugs

Please open an issue at <https://github.com/dm-k1/reprokit/issues>. A
minimal example with the reported numbers as strings helps most.

## Citation

Run `citation("reprokit")` for the citation.

## Licence

MIT, see the file `LICENSE`.

## Prior art

reprokit builds on these rather than replacing them:

- [statcheck](https://github.com/MicheleNuijten/statcheck) (Nuijten and
  Epskamp): recomputes p values from reported test statistics.
- JATSdecoder `get.stats()` (Böschen): extracts statistical results from
  articles.
- scrutiny (Jung): error detection for reported summary statistics,
  including GRIM.
- rsprite2 (Wallrich): SPRITE, reconstructing possible samples from a
  mean and SD.
- unsum and CLOSURE (Jung): the same reconstruction, by exhaustive
  search.
- Nick Brown’s `f_range()`: the range of F values consistent with
  rounded means and SDs.
- RIVETS (Brown and Heathers): a checklist for detecting problems in a
  study report.
- [synthpop](https://www.synthpop.org.uk/) (Nowok, Raab and Dibben):
  synthetic data.
- faux (DeBruine): simulating data from a specified structure.
- DataSHIELD: analysis without moving the data.
- metacheck (DeBruine, Lakens and others): automated checks of reported
  results.
