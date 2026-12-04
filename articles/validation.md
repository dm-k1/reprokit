# Validation

This vignette says what evidence backs the claims the package makes.
Every number quoted about the package comes from a script in
`inst/validation/`, which you can run yourself. Running them takes
minutes to an hour, so this vignette does not run them: it shows the
results each script wrote to `inst/validation/results/` when it last
ran, from the final tree of this release. Each result starts with a
header that gives the script, the seed, the package version, the date
and the R version, and ends with the script’s PASS or FAIL line.

To rerun a script, use a source checkout of the repository (GitHub:
`dm-k1/reprokit`). The scripts call internal functions, so from the
repository root run, for example:

``` r

devtools::load_all()
source("inst/validation/check-false-positives.R")
```

They do not run from the installed package. Each rerun overwrites its
results file.

## Coverage table (generated from the registry)

``` r

library(reprokit)
knitr::kable(coverage_table())
```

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

## 1. Round trip

Script: `inst/validation/roundtrip-simulation.R`. The round-trip check
(the internal `reproduce`, which
[`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
uses underneath) on the
[`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md)
result matches the original analysis, for every supported test, over
random designs (scaled difference below 1e-8).

    script: inst/validation/roundtrip-simulation.R
    seed: 20261122
    package: reprokit 0.1.0
    date: 2026-11-26
    R: R version 4.6.1 (2026-06-24)


    chisq_gof from a chisq.test() result: route works (add it to result_designs)
                            handler designs worst_absolute worst_scaled
                 chisq_independence     200       0.00e+00     0.00e+00
                          chisq_gof     200       0.00e+00     0.00e+00
                      t_independent     200       4.26e-14     6.27e-15
                       t_one_sample     200       7.11e-15     3.58e-16
                           t_paired     200       4.97e-14     4.31e-15
                        cor_pearson     200       0.00e+00     0.00e+00
                                 lm     200       8.56e-09     6.63e-13
                          lm_simple     200       1.60e-06     3.53e-12
                        lm_multiple     200       6.24e-09     3.73e-13
                      lm_moderation     200       3.18e-08     7.05e-13
             mediation_simple_small     200       1.78e-14     3.89e-15
             mediation_simple_large     200       8.76e-12     1.03e-12
              mediation_simple_near     200       3.09e-08     3.43e-11
              anova_oneway_balanced     200       5.68e-14     2.19e-15
            anova_oneway_unbalanced     200       1.42e-14     2.11e-15
           anova_factorial_balanced     200       5.79e-13     5.79e-13
     anova_factorial_unbalanced_III     200       2.10e-13     1.84e-13
      anova_factorial_unbalanced_II     200       4.04e-12     4.04e-12
       anova_factorial_unbalanced_I     200       4.55e-13     1.32e-14
          t_independent_from_result     200       4.26e-14     8.85e-16
           t_one_sample_from_result     200       3.55e-15     4.16e-16
               t_paired_from_result     200       4.26e-14     2.44e-15
            cor_pearson_from_result     200       0.00e+00     0.00e+00
     chisq_independence_from_result     200       0.00e+00     0.00e+00
           anova_oneway_from_result     200       2.13e-14     1.44e-15
        anova_factorial_from_result     200       4.00e-13     4.00e-13
         mediation_two_models_small     200       1.95e-14     2.89e-15
         mediation_two_models_large     200       1.12e-11     8.81e-13
          mediation_two_models_near     200       2.70e-08     3.62e-11
     base_R_worst_scaled compared result
                0.00e+00        5   PASS
                0.00e+00        5   PASS
                6.27e-15        6   PASS
                3.58e-16        6   PASS
                4.31e-15        6   PASS
                0.00e+00        6   PASS
                6.63e-13        9   PASS
                3.53e-12       18   PASS
                3.73e-13       24   PASS
                7.05e-13       30   PASS
                3.89e-15       21   PASS
                1.03e-12       21   PASS
                3.43e-11       21   PASS
                1.25e-14        5   PASS
                1.07e-14        5   PASS
                5.79e-13       13   PASS
                1.84e-13       13   PASS
                4.04e-12       13   PASS
                1.32e-14       13   PASS
                8.85e-16        6   PASS
                4.16e-16        6   PASS
                2.44e-15        6   PASS
                0.00e+00        6   PASS
                0.00e+00        5   PASS
                6.12e-15        5   PASS
                4.00e-13       13   PASS
                2.89e-15       21   PASS
                8.81e-13       21   PASS
                3.62e-11       21   PASS

    PASS: 29 of 29 rows within 1e-08 (scaled) of reported() and of base R on the raw data

## 2. False positives (release gate)

Script: `inst/validation/check-false-positives.R`. Correctly reported,
correctly rounded output of every supported test is never flagged
inconsistent, and
[`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
never errors on it. The release gate is 0 false positives.

    script: inst/validation/check-false-positives.R
    seed: 20261123
    package: reprokit 0.1.0
    date: 2026-12-03
    R: R version 4.6.2 (2026-10-29)

    tasks: 690 chunks of up to 15 designs; cores: 6 
                          handler designs checks checked % min % ties |r|>=.995
                         t_paired     300   3020      65.9    60    0        59
                       t_paired_d     300   1500      37.5    30    0        51
                      cor_pearson     300   3555      85.6    70    0        65
            t_independent_student     300   3000      96.2    75    0         0
              t_independent_welch     300   2700      82.2    75    0         0
                     t_one_sample     300   2700      95.5    90    0         0
                     anova_oneway     300   3300      77.8    75    0         0
     anova_oneway_negative_omega2     493   5423      78.4    75    0         0
                  anova_factorial     300   3300      91.8    85    0         0
              anova_factorial_2x2     300   3300      96.6    90    0         0
               chisq_independence     252   2268      75.7    70    0         0
           chisq_independence_2x2     282   2538      75.6    70    0         0
                        chisq_gof     300   2700      75.6    70    0         0
                 chisq_gof_w_gt_1     300   2700      75.9    70    0         0
                        lm_simple     300   7200      86.1    80    0         0
               lm_simple_weighted     300   7200      86.2    80    0         0
                      lm_multiple     300   6000      77.8    75    0         0
               lm_multiple_factor     300   6000      77.8    75    0         0
             lm_multiple_weighted     300   6000      77.7    75    0         0
                    lm_moderation     300   6000      77.8    75    0         0
           lm_moderation_weighted     300   6000      78.1    75    0         0
                  mediation_small     600   6759      85.7    75    0         0
                  mediation_large     600   6777      85.7    75    0         0
                  mediation_mixed     600   6764      85.8    75    0         0
            t_welch_df_0_decimals     300   2700      81.8    75    0         0
                   likert_student     300   3000      96.0    75   27         0
                     likert_welch     300   2700      83.1    75   20         0
       likert_welch_df_0_decimals     298   2682      83.6    75   35         0
                likert_one_sample     300   2700      95.9    90   11         0
                    likert_paired     180   1812      65.8    60   14         0
                   likert_pearson     300   3600      89.2    75    0         0
                 one_sided_paired     150   1660      69.0    60    0         0
                one_sided_pearson     150   1932      88.0    75    0         0
                one_sided_student     150   1500      95.7    75    0         0
                  one_sided_welch     150   1500      82.3    75    0         0
             one_sided_one_sample     150   1500      96.4    90    0         0
         one_sided_likert_student     198   1980      95.3    75   16         0
      one_sided_likert_one_sample     200   2000      95.9    90    7         0
                lm_simple_small_n     150   3600      86.0    80    0         0
              lm_multiple_small_n     150   3000      77.7    75    0         0
            lm_moderation_small_n     150   3000      77.7    75    0         0
     n<=6 sd 0 dec yates w>1 unbalanced df 0 dec one-sided false_positives errors
      132       88     0   0          0        0         0               0      0
      114       90     0   0          0        0         0               0      0
      133        0     0   0          0        0         0               0      0
      209       92     0   0          0        0         0               0      0
      208       86     0   0          0        0         0               0      0
      133       89     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0        175        0         0               0      0
        0        0     0   0        177        0         0               0      0
        0        0    15   0          0        0         0               0      0
        0        0   133   0          0        0         0               0      0
        0        0     0 184          0        0         0               0      0
        0        0     0 276          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0      300         0               0      0
       62       66     0   0          0        0         0               0      0
       72       56     0   0          0        0         0               0      0
        0        0     0   0          0      298         0               0      0
       40       64     0   0          0        0         0               0      0
       16       36     0   0          0        0         0               0      0
       40        0     0   0          0        0         0               0      0
        0        0     0   0          0        0       150               0      0
        0        0     0   0          0        0       150               0      0
        0        0     0   0          0        0       150               0      0
        0        0     0   0          0        0       150               0      0
        0        0     0   0          0        0       150               0      0
        0        0     0   0          0        0       198               0      0
        0        0     0   0          0        0       200               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0
        0        0     0   0          0        0         0               0      0

    Status of every reported number, per handler/variant:
                          handler coherent not checkable not reproducible
                         t_paired     7345          2203               43
                       t_paired_d     3021          2161               37
                      cor_pearson     7194           856                0
            t_independent_student     7204           324                0
              t_independent_welch     6373           329                0
                     t_one_sample     6567           662                0
                     anova_oneway     8328           712                0
     anova_oneway_negative_omega2    13764          1145                0
                  anova_factorial    11709           367                0
              anova_factorial_2x2    10890            66                0
               chisq_independence     3259             0               14
           chisq_independence_2x2     3408             0              111
                        chisq_gof     3962             0                0
                 chisq_gof_w_gt_1     3966             0                0
                        lm_simple    35311          1200              552
               lm_simple_weighted    35410          1205              566
                      lm_multiple    62327          6459             2408
               lm_multiple_factor    65452          6797             2582
             lm_multiple_weighted    63641          6586             2468
                    lm_moderation    60956          6147             2256
           lm_moderation_weighted    62193          6232             2314
                  mediation_small   109662         13870                0
                  mediation_large   109854         13897                0
                  mediation_mixed   109842         13814                0
            t_welch_df_0_decimals     6337           326                0
                   likert_student     7118           314                0
                     likert_welch     6431           325                0
       likert_welch_df_0_decimals     6435           328                0
                likert_one_sample     6553           659                0
                    likert_paired     4570          1196               21
                   likert_pearson     7715           647                0
                 one_sided_paired     4267          1118               29
                one_sided_pearson     3973           393                0
                one_sided_student     3898           158                0
                  one_sided_welch     3568           164                0
             one_sided_one_sample     3764           330                0
         one_sided_likert_student     5051           215                0
      one_sided_likert_one_sample     4961           449                0
                lm_simple_small_n    17436           635              296
              lm_multiple_small_n    30158          3159             1180
            lm_moderation_small_n    30560          3050             1132
     unconfirmed verified
            1725     4444
             363     2043
             912     4733
             870     5977
            1817     5248
             854     5420
            1633     6238
            2671    10264
            1937     3982
             525     6473
             143     4135
             366     4568
             149     4856
             128     4929
            3126     4018
            3079     4019
            6246     2485
            6789     2481
            6493     2479
            6201     2482
            6335     2489
            7490    18657
            7765    18872
            7581    18939
            1819     5232
             910     6041
            1563     5385
            1510     5357
             722     5563
             877     2890
             650     5193
             867     2990
             408     3456
             476     3594
            1135     3252
             374     3484
             593     4804
             512     4686
            1552     2018
            3188     1237
            3234     1248

    one-way designs with F < 1 and a negative omega2 checked and not flagged: 493 
    goodness-of-fit designs with w > 1 checked and not flagged: 276 
    integer-data draws printed half-even and half-up that met an exact tie (the two printings differ):
                 likert_student                likert_welch 
                             27                          20 
     likert_welch_df_0_decimals           likert_one_sample 
                             35                          11 
                  likert_paired    one_sided_likert_student 
                             14                          16 
    one_sided_likert_one_sample 
                              7 
    not tested: one-sided papers for oneway, factorial, chisq, gof (upper-tail tests, no tail to state), lm and mediation (no tail variant)
    runtime (min): 288.2 

    PASS: false positives = 0, errors = 0, groups below their checked-share minimum = 0

## 3. Known answers

Script: `inst/validation/check-known-answers.R`. Published or
hand-computed cases give the expected status and range.

    script: inst/validation/check-known-answers.R
    seed: none (fixed cases)
    package: reprokit 0.1.0
    date: 2026-12-04
    R: R version 4.6.2 (2026-10-29)

    == Table 7.8, row 2: recomputed ranges beside the reported values ==
    n = 24 and 18; M and SD to the unit (box +/- 0.5);
    p range is from t's interval 2.8765 to 2.8775
                      quantity reported range_lower range_upper reported_inside
                    t, Student    2.877       2.855       2.983            TRUE
                      t, Welch    2.877       3.125       3.270           FALSE
                   df, Student   40.000      40.000      40.000            TRUE
                     df, Welch   40.000      34.649      35.248           FALSE
         Cohen's d (pooled SD)    0.840       0.890       0.930           FALSE
     p from t = 2.877 at df 40    0.006       0.006       0.006            TRUE

    == The engine: check_reported("student", ...) and check_reported("welch", ...) ==
    The analysis is consistent with the reported statistics.
    Level 3: the sufficient set is reported (the numbers contain everything needed to reproduce the analysis; that is not itself a check).
    Highest level from summaries: verified
    Variants that fit: two-sided
    Tests that fit: Student's t
    Effect-size conventions that fit: none

     quantity reported                    status from descriptives  against results
            n   24, 18 coherent with the results             holds                -
            m 759, 694 coherent with the results             holds                -
           sd   87, 42 coherent with the results             holds                -
            t    2.877                  verified             holds            holds
           df       40                  verified             holds            holds
            p     .006                  verified             holds            holds
            d    0.840          not reproducible  not reproducible not reproducible

     quantity
            n
            m
           sd
            t
           df
            p
            d
                                                                                                    descriptives_against
     df_from_n; df_from_n_student; t_from_descriptives; p_from_t (via t_from_descriptives, df_from_n, df_from_n_student)
                                   t_from_descriptives; p_from_t (via t_from_descriptives, df_from_n, df_from_n_student)
                        df_from_n; t_from_descriptives; p_from_t (via t_from_descriptives, df_from_n, df_from_n_student)
                                                                                                     t_from_descriptives
                                                                                            df_from_n; df_from_n_student
                                                        p_from_t (via t_from_descriptives, df_from_n, df_from_n_student)
                                                          no variant tried reproduces it (d_from_descriptives; d_from_t)
                               results_against descriptives_range    results_range
                                             -                  -                -
                                             -                  -                -
                                             -                  -                -
                                      p_from_t   2.8546 to 2.9833                -
                                      p_from_t           40 to 40                -
                                      p_from_t   0.0048 to 0.0068 0.0064 to 0.0065
     no variant tried reproduces it (d_from_t)                  -                -
    The analysis is inconsistent with the reported statistics.
    Level 3: the sufficient set is reported (the numbers contain everything needed to reproduce the analysis; that is not itself a check).
    Highest level from summaries: verified
    Variants that fit: two-sided
    Tests that fit: none
    Effect-size conventions that fit: none

     quantity reported           status from descriptives against results
            n   24, 18     inconsistent             fails               -
            m 759, 694     inconsistent             fails               -
           sd   87, 42     inconsistent             fails               -
            t    2.877     inconsistent             fails           holds
           df       40     inconsistent             fails           holds
            p     .006     inconsistent             fails           holds
            d    0.840 not reproducible  not reproducible               -

     quantity
            n
            m
           sd
            t
           df
            p
            d
                                                              descriptives_against
     df_from_n; t_from_descriptives; p_from_t (via t_from_descriptives, df_from_n)
                t_from_descriptives; p_from_t (via t_from_descriptives, df_from_n)
     df_from_n; t_from_descriptives; p_from_t (via t_from_descriptives, df_from_n)
                                                               t_from_descriptives
                                                                         df_from_n
                                     p_from_t (via t_from_descriptives, df_from_n)
                           no convention tried reproduces it (d_from_descriptives)
     results_against descriptives_range    results_range
                   -                  -                -
                   -                  -                -
                   -                  -                -
            p_from_t   3.1252 to 3.2698                -
            p_from_t       34.6 to 35.3                -
            p_from_t   0.0024 to 0.0036 0.0063 to 0.0065
                   -                  -                -

    An inconsistency shows the numbers cannot all be correct as reported, not which one is wrong or why.

    == Assertions ==
                                                                      assertion
                                                     engine: overall consistent
                                                 engine: no number inconsistent
                                                           engine: Student fits
                                                     engine: Welch does not fit
                               engine: d is not reproducible (not inconsistent)
                                            reported t inside the Student range
                                    reported df equals Student df (n1 + n2 - 2)
                                               p from t at df 40 rounds to .006
                            fits Student, not Welch (t outside the Welch range)
                           fits Student, not Welch (df outside the Welch range)
     Cohen's d outside the pooled-d range (undeclared convention, not an error)
     holds
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE

    Cohen's d = 0.840 is outside the range the descriptives imply (0.890 to 0.930). The convention for d is not declared and the manual requires none, so this is
    an unfalsifiable value, not an inconsistency. The note's claim of unequal variance
    does not match the numbers, which fit Student.

    PASS: Table 7.8 row 2 is not flagged inconsistent; Student fits, Welch does not;
    d is not reproducible.

    == Case 2: sleep data, CI at its own level ==
     level independent_fits independent_consistent paired_fits paired_consistent
      0.90             TRUE                   TRUE        TRUE              TRUE
      0.95             TRUE                   TRUE        TRUE              TRUE
      0.99             TRUE                   TRUE        TRUE              TRUE
    paired d_z = -1.28 -> status coherent with the descriptives ; wrong sign -> not reproducible 

    PASS: sleep CIs fit their levels (4/4 groups of claims), paired d coherent with the descriptives (it rests on r) and sign-flipped d not reproducible (4/4)

    == Case 3: PlantGrowth one-way ANOVA ==
     quantity   true range_lower range_upper
            F 4.8461      4.7625      5.1555
         eta2 0.2641      0.2608      0.2764
                     assertion holds
           true F inside range  TRUE
        true eta2 inside range  TRUE
        full report consistent  TRUE
        no number inconsistent  TRUE
     f/df/p only is consistent  TRUE
      planted df2 = 29 flagged  TRUE

    PASS: PlantGrowth F and eta2 inside their ranges, correct report consistent, planted df2 flagged (6/6)

    == Case 4: chi-squared from stats::chisq.test() ==
                                      case  chisq df      p   v consistent
                   HairEyeColor Hair x Eye 138.29  9 < .001 .28       TRUE
       UCBAdmissions Admit x Gender, Yates  91.61  1 < .001 .14       TRUE
     UCBAdmissions Admit x Gender, Pearson  92.21  1 < .001 .14       TRUE
                               cyl uniform   2.31  2  0.315 .27       TRUE
                         cyl p0 = .3/.2/.5   0.51  2  0.775 .13       TRUE
     none_inconsistent variant_right wrong_df_flagged
                  TRUE          TRUE             TRUE
                  TRUE          TRUE             TRUE
                  TRUE          TRUE             TRUE
                  TRUE            NA             TRUE
                  TRUE            NA             TRUE

    PASS: correct chi-squared reports consistent, test variant identified, wrong df flagged (4/4)

    == Case 5: factorial ANOVA ==
          design type matches_published_and_aov
     ToothGrowth  III                      TRUE
     ToothGrowth   II                      TRUE
     ToothGrowth    I                      TRUE
     design type F_matches_base_R p_matches_base_R matches_car
     mtcars  III             TRUE             TRUE          NA
     mtcars   II             TRUE             TRUE          NA
     mtcars    I             TRUE             TRUE          NA
    (matches_car is NA for type I, which car::Anova() does not offer, and when car is not installed.)
          design effect type consistent none_inconsistent type_identified
     ToothGrowth      A    -       TRUE              TRUE            TRUE
     ToothGrowth      B    -       TRUE              TRUE            TRUE
     ToothGrowth     AB    -       TRUE              TRUE            TRUE
          mtcars      A  III       TRUE              TRUE            TRUE
          mtcars      B  III       TRUE              TRUE            TRUE
          mtcars     AB  III       TRUE              TRUE            TRUE
          mtcars      A   II       TRUE              TRUE            TRUE
          mtcars      B   II       TRUE              TRUE            TRUE
          mtcars     AB   II       TRUE              TRUE            TRUE
          mtcars      A    I       TRUE              TRUE            TRUE
          mtcars      B    I       TRUE              TRUE            TRUE
          mtcars     AB    I       TRUE              TRUE            TRUE
     wrong_df2_flagged
                  TRUE
                  TRUE
                  TRUE
                  TRUE
                  TRUE
                  TRUE
                  TRUE
                  TRUE
                  TRUE
                  TRUE
                  TRUE
                  TRUE
                                                            assertion holds
             ToothGrowth matches published values and aov (all types)  TRUE
                         mtcars F equals anova()/drop1() at each type  TRUE
                         mtcars p equals anova()/drop1() at each type  TRUE
                            mtcars equals car::Anova() when installed  TRUE
                  mtcars main-effect F differs across the three types  TRUE
                       mtcars interaction F is the same in every type  TRUE
                                      every correct report consistent  TRUE
                                                  no row inconsistent  TRUE
     SS type identified (mtcars) / no variant (balanced, interaction)  TRUE
                                            planted wrong df2 flagged  TRUE

    PASS: factorial known answers (10/10)

    == Case 6: regression family against summary(lm) on mtcars ==
            row coef_diff model_diff p_model_diff report_consistent
         simple  3.58e-16   7.78e-16     1.42e-24              TRUE
       multiple  3.67e-15   7.26e-16     2.07e-25              TRUE
     moderation  2.61e-14   5.29e-14     1.93e-25              TRUE
     no_inconsistent_row
                    TRUE
                    TRUE
                    TRUE

    -- mediation paths against three lm() fits --
        path  estimate scaled_diff
           a 46.160000    7.70e-16
           c -5.344500    3.32e-16
           b -0.031773    2.27e-15
     c_prime -3.877800    1.01e-15

    -- mediation report with a*b and a bootstrap CI --
              quantity reported                    status
                   b:a    46.16 coherent with the results
                   b:b    -0.03 coherent with the results
                   b:c    -5.34 coherent with the results
             b:c_prime    -3.88 coherent with the results
                  se:a     9.63 coherent with the results
                  se:b     0.01 coherent with the results
                  se:c     0.56 coherent with the results
            se:c_prime     0.63 coherent with the results
                   t:a     4.80 coherent with the results
                   t:b    -3.52 coherent with the results
                   t:c    -9.56 coherent with the results
             t:c_prime    -6.13 coherent with the results
                     n       32             not checkable
              indirect    -1.47 coherent with the results
     indirect_ci_lower    -5.00             not checkable
     indirect_ci_upper    -1.00             not checkable
                     checked_against descriptives descriptives_against
     t_from_b_se:a; indirect_from_ab         <NA>                 <NA>
     t_from_b_se:b; indirect_from_ab         <NA>                 <NA>
                       t_from_b_se:c         <NA>                 <NA>
                 t_from_b_se:c_prime         <NA>                 <NA>
                       t_from_b_se:a         <NA>                 <NA>
                       t_from_b_se:b         <NA>                 <NA>
                       t_from_b_se:c         <NA>                 <NA>
                 t_from_b_se:c_prime         <NA>                 <NA>
                       t_from_b_se:a         <NA>                 <NA>
                       t_from_b_se:b         <NA>                 <NA>
                       t_from_b_se:c         <NA>                 <NA>
                 t_from_b_se:c_prime         <NA>                 <NA>
                                <NA>         <NA>                 <NA>
                    indirect_from_ab         <NA>                 <NA>
                                <NA>         <NA>                 <NA>
                                <NA>         <NA>                 <NA>
     descriptives_range results                 results_against    results_range
                   <NA>   holds t_from_b_se:a; indirect_from_ab             <NA>
                   <NA>   holds t_from_b_se:b; indirect_from_ab             <NA>
                   <NA>   holds                   t_from_b_se:c             <NA>
                   <NA>   holds             t_from_b_se:c_prime             <NA>
                   <NA>   holds                   t_from_b_se:a             <NA>
                   <NA>   holds                   t_from_b_se:b             <NA>
                   <NA>   holds                   t_from_b_se:c             <NA>
                   <NA>   holds             t_from_b_se:c_prime             <NA>
                   <NA>   holds                   t_from_b_se:a   4.790 to 4.797
                   <NA>   holds                   t_from_b_se:b -7.000 to -1.666
                   <NA>   holds                   t_from_b_se:c -9.631 to -9.442
                   <NA>   holds             t_from_b_se:c_prime -6.216 to -6.102
                   <NA>    <NA>                            <NA>             <NA>
                   <NA>   holds                indirect_from_ab -1.616 to -1.153
                   <NA>    <NA>                            <NA>             <NA>
                   <NA>    <NA>                            <NA>             <NA>

    -- mediation path CIs against confint() at three levels --
     level consistent fits_printed_level_only moved_bound_inconsistent
      0.90       TRUE                    TRUE                     TRUE
      0.95       TRUE                    TRUE                     TRUE
      0.99       TRUE                    TRUE                     TRUE

                                                                        assertion
                                           b, SE, t, p equal summary(lm) (3 rows)
                                             R2, adjusted R2, F equal summary(lm)
                                                              model p equals pf()
                                                   each correct report consistent
                                          no inconsistent row in a correct report
                                        mediation paths equal the three lm() fits
                                                      mediation report consistent
     a*b coherent with the results, its bootstrap CI not checkable (right values)
                                    a*b and its CI not checkable (b path missing)
                                         absurd a*b does not make it inconsistent
                                path CIs from confint() consistent at 90, 95, 99%
                                      the printed level is the only one that fits
                                            a moved path CI bound is inconsistent
     holds
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE
      TRUE

    PASS: regression known answers (13/13)

    -- appendix extras against base R --
                                    extra holds
                             lm beta (wt)  TRUE
                             lm beta (hp)  TRUE
                             Student eta2  TRUE
                             one-way eta2  TRUE
                           one-way omega2  TRUE
            factorial partial eta2 (supp)  TRUE
     factorial partial eta2 (interaction)  TRUE
                   mediation R2 (a, b, c)  TRUE
                    mediation F (a, b, c)  TRUE

    PASS: appendix extras known answers (9/9)

    -- verdict tiers and covered identities --
                                                                  check holds
                                    every v1 test has the expected tier  TRUE
                               simple regression: standardized beta = r  TRUE
                                simple regression: sign(b) sqrt(R2) = r  TRUE
                               simple regression: t / sqrt(t2 + df) = r  TRUE
                            simple regression from data is apa_suffices  TRUE
                                uniform goodness of fit is apa_suffices  TRUE
                            unequal H0 proportions is apa_plus_suffices  TRUE
     Pearson from data is summaries_insufficient and appendix() refuses  TRUE
              typed paired numbers give apa_plus_suffices, no summaries  TRUE

    PASS: tier per test and covered identities (9/9)

    PASS: all known-answer sections

## 4. Planted errors

Script: `inst/validation/check-planted-errors.R`. Errors planted in
correct papers are detected, and the cases that cannot be detected from
the numbers are the ones the oracle in the script says cannot be.

    script: inst/validation/check-planted-errors.R
    seed: 20261124, 20261125
    package: reprokit 0.1.0
    date: 2026-12-03
    R: R version 4.6.2 (2026-10-29)


    == Cross-complete quantity planted errors ==
                       type            subset   n flagged % flagged
     factorial_partial_eta2               all 100     100       100
                  lm_adj_r2               all 100     100       100
                      med_f               all 100      92        92
                     med_r2               all 100      98        98
                  oneway_r2               all 100     100       100
             pearson_adj_r2               all 100     100       100
                 pearson_r2               all 100     100       100
               student_df_n               all 100     100       100
     factorial_partial_eta2 f/df/partial_eta2 100     100       100
                  oneway_r2           f/df/r2 100     100       100
               student_df_n              n/df 100     100       100
             pearson_adj_r2       n/r2/adj_r2 100     100       100
                 pearson_r2              r/r2 100     100       100
                  lm_adj_r2      r2/adj_r2/df 100     100       100
                      med_f           r2/f/df 100      92        92
                     med_r2           r2/f/df 100      98        98
           oracle     outcome Freq
       detectable     flagged  790
     undetectable     flagged    0
       detectable not flagged    0
     undetectable not flagged    8

    PASS: cross-complete planted errors, errors = 0, oracle-detectable not flagged = 0, oracle-undetectable flagged = 0, flagged on a narrow subset but not on all = 0, cells never flagged = 0

    FAIL: all planted-error sections (t/r/F, chi-squared, factorial, regression, mediation and the cross-complete quantities)
    Detection by handler x error type x reported subset
                     group       type   subset cases % flagged % unevaluable % missed
              anova_oneway   decision      all   167     100.0           0.0      0.0
              anova_oneway   decision desc+f+p   167     100.0           0.0      0.0
              anova_oneway   decision   f/df/p   167     100.0           0.0      0.0
              anova_oneway df_wrong_n      all   167     100.0           0.0      0.0
              anova_oneway df_wrong_n   f/df/p   167      25.1           0.0     74.9
              anova_oneway    f_digit      all   167      73.7           0.0     26.3
              anova_oneway    f_digit desc+f+p   167      73.7           0.0     26.3
              anova_oneway    f_digit   f/df/p   167      58.7           0.0     41.3
              anova_oneway   m_change      all   166      78.3           0.0     21.7
              anova_oneway   m_change desc+f+p   166      78.3           0.0     21.7
              anova_oneway    p_digit      all   167      94.6           0.0      5.4
              anova_oneway    p_digit desc+f+p   167      94.6           0.0      5.4
              anova_oneway    p_digit   f/df/p   167      92.8           0.0      7.2
              anova_oneway transposed      all   166      89.8           0.0     10.2
              anova_oneway transposed desc+f+p   166      89.8           0.0     10.2
              anova_oneway transposed   f/df/p   166      63.9           0.0     36.1
               cor_pearson  ci_change      all   125      97.6           0.0      2.4
               cor_pearson  ci_change  desc+ci   125      97.6           0.0      2.4
               cor_pearson   decision      all   125     100.0           0.0      0.0
               cor_pearson   decision desc+t+p   125     100.0           0.0      0.0
               cor_pearson   decision   r/df/p   125      84.0          15.2      0.8
               cor_pearson   decision   t/df/p   125     100.0           0.0      0.0
               cor_pearson df_wrong_n      all   125     100.0           0.0      0.0
               cor_pearson df_wrong_n   r/df/p   125      61.6          15.2     23.2
               cor_pearson df_wrong_n   t/df/p   125      52.8           0.0     47.2
               cor_pearson one_tailed      all   125       9.6           0.0     90.4
               cor_pearson one_tailed desc+t+p   125       9.6           0.0     90.4
               cor_pearson one_tailed   r/df/p   125       4.0           4.0     92.0
               cor_pearson one_tailed   t/df/p   125       8.0           0.0     92.0
               cor_pearson    p_digit      all   125      92.0           0.0      8.0
               cor_pearson    p_digit desc+t+p   125      92.0           0.0      8.0
               cor_pearson    p_digit   r/df/p   125      80.0           4.8     15.2
               cor_pearson    p_digit   t/df/p   125      89.6           0.0     10.4
               cor_pearson    r_digit      all   125     100.0           0.0      0.0
               cor_pearson    r_digit  desc+ci   105      97.1           0.0      2.9
               cor_pearson    r_digit desc+t+p   125     100.0           0.0      0.0
               cor_pearson    r_digit   r/df/p   125      78.4           0.0     21.6
               cor_pearson    t_digit      all   125      72.8           0.0     27.2
               cor_pearson    t_digit desc+t+p   125      72.8           0.0     27.2
               cor_pearson    t_digit   t/df/p   125      60.8           0.0     39.2
               cor_pearson transposed      all   125     100.0           0.0      0.0
               cor_pearson transposed  desc+ci   112     100.0           0.0      0.0
               cor_pearson transposed desc+t+p   125     100.0           0.0      0.0
               cor_pearson transposed   r/df/p   125      84.8           0.0     15.2
     t_independent_student  ci_change      all   125     100.0           0.0      0.0
     t_independent_student  ci_change  desc+ci   125     100.0           0.0      0.0
     t_independent_student   decision      all   125     100.0           0.0      0.0
     t_independent_student   decision desc+t+p   125     100.0           0.0      0.0
     t_independent_student   decision   t/df/p   125     100.0           0.0      0.0
     t_independent_student df_wrong_n      all   125     100.0           0.0      0.0
     t_independent_student df_wrong_n   t/df/p   125      26.4           0.0     73.6
     t_independent_student   m_change      all   125     100.0           0.0      0.0
     t_independent_student   m_change  desc+ci   125     100.0           0.0      0.0
     t_independent_student   m_change desc+t+p   125      88.0           3.2      8.8
     t_independent_student one_tailed      all   125       8.8           0.0     91.2
     t_independent_student one_tailed desc+t+p   125       8.8           0.0     91.2
     t_independent_student one_tailed   t/df/p   125       1.6           0.0     98.4
     t_independent_student    p_digit      all   125      92.8           0.0      7.2
     t_independent_student    p_digit desc+t+p   125      92.8           0.0      7.2
     t_independent_student    p_digit   t/df/p   125      86.4           0.0     13.6
     t_independent_student    t_digit      all   125      92.8           0.0      7.2
     t_independent_student    t_digit desc+t+p   125      92.8           0.0      7.2
     t_independent_student    t_digit   t/df/p   125      88.0           0.0     12.0
     t_independent_student transposed      all   125      98.4           0.0      1.6
     t_independent_student transposed desc+t+p   125      98.4           0.0      1.6
     t_independent_student transposed   t/df/p   125      92.0           0.0      8.0
       t_independent_welch  ci_change      all   125      96.8           3.2      0.0
       t_independent_welch  ci_change  desc+ci   125      96.8           3.2      0.0
       t_independent_welch   decision      all   125     100.0           0.0      0.0
       t_independent_welch   decision desc+t+p   125      99.2           0.8      0.0
       t_independent_welch   decision   t/df/p   125     100.0           0.0      0.0
       t_independent_welch df_wrong_n      all   125      96.8           0.0      3.2
       t_independent_welch df_wrong_n   t/df/p   125      68.8           0.0     31.2
       t_independent_welch   m_change      all   125      92.8           7.2      0.0
       t_independent_welch   m_change  desc+ci   125      92.8           7.2      0.0
       t_independent_welch   m_change desc+t+p   125      84.8           7.2      8.0
       t_independent_welch one_tailed      all   125      11.2           0.0     88.8
       t_independent_welch one_tailed desc+t+p   125       9.6           3.2     87.2
       t_independent_welch one_tailed   t/df/p   125       4.8           0.0     95.2
       t_independent_welch    p_digit      all   125      92.8           0.0      7.2
       t_independent_welch    p_digit desc+t+p   125      87.2           3.2      9.6
       t_independent_welch    p_digit   t/df/p   125      83.2           0.0     16.8
       t_independent_welch    t_digit      all   125      85.6           0.0     14.4
       t_independent_welch    t_digit desc+t+p   125      83.2           2.4     14.4
       t_independent_welch    t_digit   t/df/p   125      75.2           0.0     24.8
       t_independent_welch transposed      all   125      98.4           0.0      1.6
       t_independent_welch transposed desc+t+p   125      88.8           8.0      3.2
       t_independent_welch transposed   t/df/p   125      95.2           0.0      4.8
              t_one_sample  ci_change      all   125     100.0           0.0      0.0
              t_one_sample  ci_change  desc+ci   125     100.0           0.0      0.0
              t_one_sample   decision      all   125     100.0           0.0      0.0
              t_one_sample   decision desc+t+p   125     100.0           0.0      0.0
              t_one_sample   decision   t/df/p   125     100.0           0.0      0.0
              t_one_sample df_wrong_n      all   125     100.0           0.0      0.0
              t_one_sample df_wrong_n   t/df/p   125      52.0           0.0     48.0
              t_one_sample   m_change      all   125     100.0           0.0      0.0
              t_one_sample   m_change  desc+ci   125     100.0           0.0      0.0
              t_one_sample   m_change desc+t+p   125      84.8           8.0      7.2
              t_one_sample one_tailed      all   125      11.2           0.0     88.8
              t_one_sample one_tailed desc+t+p   125      11.2           0.0     88.8
              t_one_sample one_tailed   t/df/p   125       7.2           0.0     92.8
              t_one_sample    p_digit      all   125      95.2           0.0      4.8
              t_one_sample    p_digit desc+t+p   125      95.2           0.0      4.8
              t_one_sample    p_digit   t/df/p   125      92.8           0.0      7.2
              t_one_sample    t_digit      all   125      80.8           0.0     19.2
              t_one_sample    t_digit desc+t+p   125      80.8           0.0     19.2
              t_one_sample    t_digit   t/df/p   125      68.8           0.0     31.2
              t_one_sample transposed      all   125      96.8           0.0      3.2
              t_one_sample transposed desc+t+p   125      96.8           0.0      3.2
              t_one_sample transposed   t/df/p   125      81.6           0.0     18.4
                  t_paired  ci_change      all   125      91.2           0.0      8.8
                  t_paired  ci_change  desc+ci   125      91.2           0.0      8.8
                  t_paired   decision      all   125     100.0           0.0      0.0
                  t_paired   decision desc+t+p   125     100.0           0.0      0.0
                  t_paired   decision   t/df/p   125     100.0           0.0      0.0
                  t_paired df_wrong_n      all   125     100.0           0.0      0.0
                  t_paired df_wrong_n   t/df/p   125      47.2           0.0     52.8
                  t_paired   m_change      all   125      92.8           0.0      7.2
                  t_paired   m_change  desc+ci   125      91.2           0.0      8.8
                  t_paired   m_change desc+t+p   125      74.4          10.4     15.2
                  t_paired one_tailed      all   125      10.4           0.0     89.6
                  t_paired one_tailed desc+t+p   125      10.4           0.0     89.6
                  t_paired one_tailed   t/df/p   125       7.2           0.0     92.8
                  t_paired    p_digit      all   125      94.4           0.0      5.6
                  t_paired    p_digit desc+t+p   125      94.4           0.0      5.6
                  t_paired    p_digit   t/df/p   125      92.8           0.0      7.2
                  t_paired    t_digit      all   125      69.6           0.0     30.4
                  t_paired    t_digit desc+t+p   125      69.6           0.0     30.4
                  t_paired    t_digit   t/df/p   125      64.8           0.0     35.2
                  t_paired transposed      all   125      88.0           0.0     12.0
                  t_paired transposed desc+t+p   125      88.0           0.0     12.0
                  t_paired transposed   t/df/p   125      75.2           0.0     24.8

    Detection by size of the error (digit changes, M, df; decision errors are all large)
                     group       type  size   subset cases % flagged % unevaluable % missed
              anova_oneway df_wrong_n n<=10      all    10     100.0           0.0      0.0
              anova_oneway df_wrong_n n<=10   f/df/p    10     100.0           0.0      0.0
              anova_oneway df_wrong_n  n>10      all   157     100.0           0.0      0.0
              anova_oneway df_wrong_n  n>10   f/df/p   157      20.4           0.0     79.6
              anova_oneway    f_digit large      all   127      78.7           0.0     21.3
              anova_oneway    f_digit large desc+f+p   127      78.7           0.0     21.3
              anova_oneway    f_digit large   f/df/p   127      62.2           0.0     37.8
              anova_oneway    f_digit small      all    40      57.5           0.0     42.5
              anova_oneway    f_digit small desc+f+p    40      57.5           0.0     42.5
              anova_oneway    f_digit small   f/df/p    40      47.5           0.0     52.5
              anova_oneway   m_change large      all   115      81.7           0.0     18.3
              anova_oneway   m_change large desc+f+p   115      81.7           0.0     18.3
              anova_oneway   m_change small      all    51      70.6           0.0     29.4
              anova_oneway   m_change small desc+f+p    51      70.6           0.0     29.4
              anova_oneway    p_digit large      all   120     100.0           0.0      0.0
              anova_oneway    p_digit large desc+f+p   120     100.0           0.0      0.0
              anova_oneway    p_digit large   f/df/p   120     100.0           0.0      0.0
              anova_oneway    p_digit small      all    47      80.9           0.0     19.1
              anova_oneway    p_digit small desc+f+p    47      80.9           0.0     19.1
              anova_oneway    p_digit small   f/df/p    47      74.5           0.0     25.5
              anova_oneway transposed large      all   140      93.6           0.0      6.4
              anova_oneway transposed large desc+f+p   140      93.6           0.0      6.4
              anova_oneway transposed large   f/df/p   140      63.6           0.0     36.4
              anova_oneway transposed small      all    26      69.2           0.0     30.8
              anova_oneway transposed small desc+f+p    26      69.2           0.0     30.8
              anova_oneway transposed small   f/df/p    26      65.4           0.0     34.6
               cor_pearson  ci_change large      all    87      96.6           0.0      3.4
               cor_pearson  ci_change large  desc+ci    87      96.6           0.0      3.4
               cor_pearson  ci_change small      all    38     100.0           0.0      0.0
               cor_pearson  ci_change small  desc+ci    38     100.0           0.0      0.0
               cor_pearson df_wrong_n n<=10      all    85     100.0           0.0      0.0
               cor_pearson df_wrong_n n<=10   r/df/p    85      76.5          17.6      5.9
               cor_pearson df_wrong_n n<=10   t/df/p    85      75.3           0.0     24.7
               cor_pearson df_wrong_n  n>10      all    40     100.0           0.0      0.0
               cor_pearson df_wrong_n  n>10   r/df/p    40      30.0          10.0     60.0
               cor_pearson df_wrong_n  n>10   t/df/p    40       5.0           0.0     95.0
               cor_pearson one_tailed large      all   125       9.6           0.0     90.4
               cor_pearson one_tailed large desc+t+p   125       9.6           0.0     90.4
               cor_pearson one_tailed large   r/df/p   125       4.0           4.0     92.0
               cor_pearson one_tailed large   t/df/p   125       8.0           0.0     92.0
               cor_pearson    p_digit large      all    85     100.0           0.0      0.0
               cor_pearson    p_digit large desc+t+p    85     100.0           0.0      0.0
               cor_pearson    p_digit large   r/df/p    85      94.1           3.5      2.4
               cor_pearson    p_digit large   t/df/p    85     100.0           0.0      0.0
               cor_pearson    p_digit small      all    40      75.0           0.0     25.0
               cor_pearson    p_digit small desc+t+p    40      75.0           0.0     25.0
               cor_pearson    p_digit small   r/df/p    40      50.0           7.5     42.5
               cor_pearson    p_digit small   t/df/p    40      67.5           0.0     32.5
               cor_pearson    r_digit large      all    74     100.0           0.0      0.0
               cor_pearson    r_digit large  desc+ci    63      98.4           0.0      1.6
               cor_pearson    r_digit large desc+t+p    74     100.0           0.0      0.0
               cor_pearson    r_digit large   r/df/p    74      86.5           0.0     13.5
               cor_pearson    r_digit small      all    51     100.0           0.0      0.0
               cor_pearson    r_digit small  desc+ci    42      95.2           0.0      4.8
               cor_pearson    r_digit small desc+t+p    51     100.0           0.0      0.0
               cor_pearson    r_digit small   r/df/p    51      66.7           0.0     33.3
               cor_pearson    t_digit large      all    92      76.1           0.0     23.9
               cor_pearson    t_digit large desc+t+p    92      76.1           0.0     23.9
               cor_pearson    t_digit large   t/df/p    92      62.0           0.0     38.0
               cor_pearson    t_digit small      all    33      63.6           0.0     36.4
               cor_pearson    t_digit small desc+t+p    33      63.6           0.0     36.4
               cor_pearson    t_digit small   t/df/p    33      57.6           0.0     42.4
               cor_pearson transposed large      all    78     100.0           0.0      0.0
               cor_pearson transposed large  desc+ci    69     100.0           0.0      0.0
               cor_pearson transposed large desc+t+p    78     100.0           0.0      0.0
               cor_pearson transposed large   r/df/p    78      94.9           0.0      5.1
               cor_pearson transposed small      all    47     100.0           0.0      0.0
               cor_pearson transposed small  desc+ci    43     100.0           0.0      0.0
               cor_pearson transposed small desc+t+p    47     100.0           0.0      0.0
               cor_pearson transposed small   r/df/p    47      68.1           0.0     31.9
     t_independent_student  ci_change large      all    84     100.0           0.0      0.0
     t_independent_student  ci_change large  desc+ci    84     100.0           0.0      0.0
     t_independent_student  ci_change small      all    41     100.0           0.0      0.0
     t_independent_student  ci_change small  desc+ci    41     100.0           0.0      0.0
     t_independent_student df_wrong_n n<=10      all    22     100.0           0.0      0.0
     t_independent_student df_wrong_n n<=10   t/df/p    22      72.7           0.0     27.3
     t_independent_student df_wrong_n  n>10      all   103     100.0           0.0      0.0
     t_independent_student df_wrong_n  n>10   t/df/p   103      16.5           0.0     83.5
     t_independent_student   m_change large      all    86     100.0           0.0      0.0
     t_independent_student   m_change large  desc+ci    86     100.0           0.0      0.0
     t_independent_student   m_change large desc+t+p    86      90.7           3.5      5.8
     t_independent_student   m_change small      all    39     100.0           0.0      0.0
     t_independent_student   m_change small  desc+ci    39     100.0           0.0      0.0
     t_independent_student   m_change small desc+t+p    39      82.1           2.6     15.4
     t_independent_student one_tailed large      all   125       8.8           0.0     91.2
     t_independent_student one_tailed large desc+t+p   125       8.8           0.0     91.2
     t_independent_student one_tailed large   t/df/p   125       1.6           0.0     98.4
     t_independent_student    p_digit large      all    79      98.7           0.0      1.3
     t_independent_student    p_digit large desc+t+p    79      98.7           0.0      1.3
     t_independent_student    p_digit large   t/df/p    79      98.7           0.0      1.3
     t_independent_student    p_digit small      all    46      82.6           0.0     17.4
     t_independent_student    p_digit small desc+t+p    46      82.6           0.0     17.4
     t_independent_student    p_digit small   t/df/p    46      65.2           0.0     34.8
     t_independent_student    t_digit large      all    96      96.9           0.0      3.1
     t_independent_student    t_digit large desc+t+p    96      96.9           0.0      3.1
     t_independent_student    t_digit large   t/df/p    96      91.7           0.0      8.3
     t_independent_student    t_digit small      all    29      79.3           0.0     20.7
     t_independent_student    t_digit small desc+t+p    29      79.3           0.0     20.7
     t_independent_student    t_digit small   t/df/p    29      75.9           0.0     24.1
     t_independent_student transposed large      all   102      98.0           0.0      2.0
     t_independent_student transposed large desc+t+p   102      98.0           0.0      2.0
     t_independent_student transposed large   t/df/p   102      91.2           0.0      8.8
     t_independent_student transposed small      all    23     100.0           0.0      0.0
     t_independent_student transposed small desc+t+p    23     100.0           0.0      0.0
     t_independent_student transposed small   t/df/p    23      95.7           0.0      4.3
       t_independent_welch  ci_change large      all    78      97.4           2.6      0.0
       t_independent_welch  ci_change large  desc+ci    78      97.4           2.6      0.0
       t_independent_welch  ci_change small      all    47      95.7           4.3      0.0
       t_independent_welch  ci_change small  desc+ci    47      95.7           4.3      0.0
       t_independent_welch df_wrong_n n<=10      all    26      96.2           0.0      3.8
       t_independent_welch df_wrong_n n<=10   t/df/p    26      69.2           0.0     30.8
       t_independent_welch df_wrong_n  n>10      all    99      97.0           0.0      3.0
       t_independent_welch df_wrong_n  n>10   t/df/p    99      68.7           0.0     31.3
       t_independent_welch   m_change large      all    92      92.4           7.6      0.0
       t_independent_welch   m_change large  desc+ci    92      92.4           7.6      0.0
       t_independent_welch   m_change large desc+t+p    92      85.9           7.6      6.5
       t_independent_welch   m_change small      all    33      93.9           6.1      0.0
       t_independent_welch   m_change small  desc+ci    33      93.9           6.1      0.0
       t_independent_welch   m_change small desc+t+p    33      81.8           6.1     12.1
       t_independent_welch one_tailed large      all   125      11.2           0.0     88.8
       t_independent_welch one_tailed large desc+t+p   125       9.6           3.2     87.2
       t_independent_welch one_tailed large   t/df/p   125       4.8           0.0     95.2
       t_independent_welch    p_digit large      all    75     100.0           0.0      0.0
       t_independent_welch    p_digit large desc+t+p    75      94.7           4.0      1.3
       t_independent_welch    p_digit large   t/df/p    75     100.0           0.0      0.0
       t_independent_welch    p_digit small      all    50      82.0           0.0     18.0
       t_independent_welch    p_digit small desc+t+p    50      76.0           2.0     22.0
       t_independent_welch    p_digit small   t/df/p    50      58.0           0.0     42.0
       t_independent_welch    t_digit large      all    87      94.3           0.0      5.7
       t_independent_welch    t_digit large desc+t+p    87      89.7           3.4      6.9
       t_independent_welch    t_digit large   t/df/p    87      82.8           0.0     17.2
       t_independent_welch    t_digit small      all    38      65.8           0.0     34.2
       t_independent_welch    t_digit small desc+t+p    38      68.4           0.0     31.6
       t_independent_welch    t_digit small   t/df/p    38      57.9           0.0     42.1
       t_independent_welch transposed large      all    94      98.9           0.0      1.1
       t_independent_welch transposed large desc+t+p    94      88.3           8.5      3.2
       t_independent_welch transposed large   t/df/p    94      94.7           0.0      5.3
       t_independent_welch transposed small      all    31      96.8           0.0      3.2
       t_independent_welch transposed small desc+t+p    31      90.3           6.5      3.2
       t_independent_welch transposed small   t/df/p    31      96.8           0.0      3.2
              t_one_sample  ci_change large      all    90     100.0           0.0      0.0
              t_one_sample  ci_change large  desc+ci    90     100.0           0.0      0.0
              t_one_sample  ci_change small      all    35     100.0           0.0      0.0
              t_one_sample  ci_change small  desc+ci    35     100.0           0.0      0.0
              t_one_sample df_wrong_n n<=10      all    74     100.0           0.0      0.0
              t_one_sample df_wrong_n n<=10   t/df/p    74      85.1           0.0     14.9
              t_one_sample df_wrong_n  n>10      all    51     100.0           0.0      0.0
              t_one_sample df_wrong_n  n>10   t/df/p    51       3.9           0.0     96.1
              t_one_sample   m_change large      all    78     100.0           0.0      0.0
              t_one_sample   m_change large  desc+ci    78     100.0           0.0      0.0
              t_one_sample   m_change large desc+t+p    78      85.9           6.4      7.7
              t_one_sample   m_change small      all    47     100.0           0.0      0.0
              t_one_sample   m_change small  desc+ci    47     100.0           0.0      0.0
              t_one_sample   m_change small desc+t+p    47      83.0          10.6      6.4
              t_one_sample one_tailed large      all   125      11.2           0.0     88.8
              t_one_sample one_tailed large desc+t+p   125      11.2           0.0     88.8
              t_one_sample one_tailed large   t/df/p   125       7.2           0.0     92.8
              t_one_sample    p_digit large      all    92     100.0           0.0      0.0
              t_one_sample    p_digit large desc+t+p    92     100.0           0.0      0.0
              t_one_sample    p_digit large   t/df/p    92     100.0           0.0      0.0
              t_one_sample    p_digit small      all    33      81.8           0.0     18.2
              t_one_sample    p_digit small desc+t+p    33      81.8           0.0     18.2
              t_one_sample    p_digit small   t/df/p    33      72.7           0.0     27.3
              t_one_sample    t_digit large      all    98      82.7           0.0     17.3
              t_one_sample    t_digit large desc+t+p    98      82.7           0.0     17.3
              t_one_sample    t_digit large   t/df/p    98      70.4           0.0     29.6
              t_one_sample    t_digit small      all    27      74.1           0.0     25.9
              t_one_sample    t_digit small desc+t+p    27      74.1           0.0     25.9
              t_one_sample    t_digit small   t/df/p    27      63.0           0.0     37.0
              t_one_sample transposed large      all   104      98.1           0.0      1.9
              t_one_sample transposed large desc+t+p   104      98.1           0.0      1.9
              t_one_sample transposed large   t/df/p   104      81.7           0.0     18.3
              t_one_sample transposed small      all    21      90.5           0.0      9.5
              t_one_sample transposed small desc+t+p    21      90.5           0.0      9.5
              t_one_sample transposed small   t/df/p    21      81.0           0.0     19.0
                  t_paired  ci_change large      all    86      93.0           0.0      7.0
                  t_paired  ci_change large  desc+ci    86      93.0           0.0      7.0
                  t_paired  ci_change small      all    39      87.2           0.0     12.8
                  t_paired  ci_change small  desc+ci    39      87.2           0.0     12.8
                  t_paired df_wrong_n n<=10      all    76     100.0           0.0      0.0
                  t_paired df_wrong_n n<=10   t/df/p    76      75.0           0.0     25.0
                  t_paired df_wrong_n  n>10      all    49     100.0           0.0      0.0
                  t_paired df_wrong_n  n>10   t/df/p    49       4.1           0.0     95.9
                  t_paired   m_change large      all    82      96.3           0.0      3.7
                  t_paired   m_change large  desc+ci    82      96.3           0.0      3.7
                  t_paired   m_change large desc+t+p    82      75.6          11.0     13.4
                  t_paired   m_change small      all    43      86.0           0.0     14.0
                  t_paired   m_change small  desc+ci    43      81.4           0.0     18.6
                  t_paired   m_change small desc+t+p    43      72.1           9.3     18.6
                  t_paired one_tailed large      all   125      10.4           0.0     89.6
                  t_paired one_tailed large desc+t+p   125      10.4           0.0     89.6
                  t_paired one_tailed large   t/df/p   125       7.2           0.0     92.8
                  t_paired    p_digit large      all    92     100.0           0.0      0.0
                  t_paired    p_digit large desc+t+p    92     100.0           0.0      0.0
                  t_paired    p_digit large   t/df/p    92     100.0           0.0      0.0
                  t_paired    p_digit small      all    33      78.8           0.0     21.2
                  t_paired    p_digit small desc+t+p    33      78.8           0.0     21.2
                  t_paired    p_digit small   t/df/p    33      72.7           0.0     27.3
                  t_paired    t_digit large      all    93      74.2           0.0     25.8
                  t_paired    t_digit large desc+t+p    93      74.2           0.0     25.8
                  t_paired    t_digit large   t/df/p    93      67.7           0.0     32.3
                  t_paired    t_digit small      all    32      56.2           0.0     43.8
                  t_paired    t_digit small desc+t+p    32      56.2           0.0     43.8
                  t_paired    t_digit small   t/df/p    32      56.2           0.0     43.8
                  t_paired transposed large      all   107      87.9           0.0     12.1
                  t_paired transposed large desc+t+p   107      87.9           0.0     12.1
                  t_paired transposed large   t/df/p   107      72.9           0.0     27.1
                  t_paired transposed small      all    18      88.9           0.0     11.1
                  t_paired transposed small desc+t+p    18      88.9           0.0     11.1
                  t_paired transposed small   t/df/p    18      88.9           0.0     11.1

    CI bound changed by 5 to 20 units (ci_change), by confidence level of the paper
                     group  subset level cases % flagged % unevaluable % missed
               cor_pearson     all  0.90    32      96.9           0.0      3.1
               cor_pearson     all  0.95    56      98.2           0.0      1.8
               cor_pearson     all  0.99    37      97.3           0.0      2.7
               cor_pearson desc+ci  0.90    32      96.9           0.0      3.1
               cor_pearson desc+ci  0.95    56      98.2           0.0      1.8
               cor_pearson desc+ci  0.99    37      97.3           0.0      2.7
     t_independent_student     all  0.90    25     100.0           0.0      0.0
     t_independent_student     all  0.95    62     100.0           0.0      0.0
     t_independent_student     all  0.99    38     100.0           0.0      0.0
     t_independent_student desc+ci  0.90    25     100.0           0.0      0.0
     t_independent_student desc+ci  0.95    62     100.0           0.0      0.0
     t_independent_student desc+ci  0.99    38     100.0           0.0      0.0
       t_independent_welch     all  0.90    29     100.0           0.0      0.0
       t_independent_welch     all  0.95    59      93.2           6.8      0.0
       t_independent_welch     all  0.99    37     100.0           0.0      0.0
       t_independent_welch desc+ci  0.90    29     100.0           0.0      0.0
       t_independent_welch desc+ci  0.95    59      93.2           6.8      0.0
       t_independent_welch desc+ci  0.99    37     100.0           0.0      0.0
              t_one_sample     all  0.90    31     100.0           0.0      0.0
              t_one_sample     all  0.95    56     100.0           0.0      0.0
              t_one_sample     all  0.99    38     100.0           0.0      0.0
              t_one_sample desc+ci  0.90    31     100.0           0.0      0.0
              t_one_sample desc+ci  0.95    56     100.0           0.0      0.0
              t_one_sample desc+ci  0.99    38     100.0           0.0      0.0
                  t_paired     all  0.90    45      93.3           0.0      6.7
                  t_paired     all  0.95    51      94.1           0.0      5.9
                  t_paired     all  0.99    29      82.8           0.0     17.2
                  t_paired desc+ci  0.90    45      93.3           0.0      6.7
                  t_paired desc+ci  0.95    51      94.1           0.0      5.9
                  t_paired desc+ci  0.99    29      82.8           0.0     17.2
    CI-only detection (desc+ci subset), independent t, % flagged: Student all levels 100 , Student 95% 100 , Welch all levels 96.8 , Welch 95% 93.2 

    Oracle check (t/df/p and r/df/p: every type; desc+t+p: t_digit, m_change, r_digit)
           oracle outcome Freq
       detectable flagged 5492
     undetectable  missed 1646
    edge cases left out: 445 
    desc+t+p oracle, finer grid (2 vertices for monotone quantities, 9 points otherwise) against the old 5-point grid: 0 of 1875 cases change class
    < table of extent 0 x 0 >
    joint-only (detectable only by tying the Student/Welch variant across relations; limitation, not a criterion):
    < table of extent 0 >
    "all" subset regression gate: cases oracle-detectable on a subset: 3081 ; not flagged on all: 0 ; Welch df-decimals (desc+t+p or t/df/p) cases excepted: 658 

    flagged on t/df/p or desc+t+p but not on all: 1 of which Welch df printed with decimals (wider df interval than the one derived from n, SD): 1 
    flagged on r/df/p but not on all (printed t is wider than the t derived from r): 0 
    one-tailed p printed as two-tailed (expected undetectable, not a criterion): papers x subsets 2000 , flagged 167 

    pooled large-error rates (%): decision_all = 100, decision_tdfp = 100, decision_desc = 99.8, decision_rdfp = 84, df_wrong_n_all = 99.5, m_large_all = 93.2 
    informational: lowest handler rate, decision/df_wrong_n/m_change-large on all (%): 81.7 
    planted papers: 6000  checks: 17134  runtime (min): 69.4 
    PASS: errors = 0, oracle-detectable not flagged = 0, oracle-undetectable flagged = 0, flagged on a subset but not on all = 0, oracle-detectable on a subset but not flagged on all = 0, cells never flagged = 0 (lowest large-error rate, informational = 81.7%)

    == Chi-squared planted errors: detection by handler x type x subset ==
                handler          type       subset   n flagged % flagged
              chisq_gof   chisq_digit   chisq/df/p 125      10       8.0
     chisq_independence   chisq_digit   chisq/df/p 100      28      28.0
              chisq_gof      df_wrong   chisq/df/p 125     125     100.0
     chisq_independence      df_wrong   chisq/df/p 100     100     100.0
              chisq_gof       p_digit   chisq/df/p 125     122      97.6
     chisq_independence       p_digit   chisq/df/p 100      99      99.0
     chisq_independence yates_pearson   chisq/df/p  97      97     100.0
              chisq_gof   chisq_digit n/chisq/df/p 125     125     100.0
     chisq_independence   chisq_digit n/chisq/df/p 100     100     100.0
              chisq_gof  count_change n/chisq/df/p 125     125     100.0
     chisq_independence  count_change n/chisq/df/p 100      99      99.0
              chisq_gof      df_wrong n/chisq/df/p 125     125     100.0
     chisq_independence      df_wrong n/chisq/df/p 100     100     100.0
              chisq_gof       p_digit n/chisq/df/p 125     125     100.0
     chisq_independence       p_digit n/chisq/df/p 100     100     100.0
     chisq_independence yates_pearson n/chisq/df/p  97      97     100.0
              chisq_gof   chisq_digit    n/chisq/p 125     125     100.0
     chisq_independence   chisq_digit    n/chisq/p 100     100     100.0
              chisq_gof  count_change    n/chisq/p 125     125     100.0
     chisq_independence  count_change    n/chisq/p 100      99      99.0
              chisq_gof       p_digit    n/chisq/p 125     125     100.0
     chisq_independence       p_digit    n/chisq/p 100     100     100.0
     chisq_independence yates_pearson    n/chisq/p  97      97     100.0

    Oracle check
           oracle outcome Freq
       detectable flagged 2348
     undetectable flagged    0
       detectable  missed    0
     undetectable  missed  193

    PASS: chi-squared planted errors, errors = 0, oracle-detectable not flagged = 0, oracle-undetectable flagged = 0, cells never flagged = 0

    == Factorial ANOVA planted errors ==
                 type   subset   n flagged % flagged
     cell_mean_change      all 120      41      34.2
            df2_wrong      all 120     120     100.0
              f_digit      all 120      85      70.8
              p_digit      all 120     112      93.3
             type_mix      all 120     102      85.0
     cell_mean_change desc+f+p 120      41      34.2
              f_digit desc+f+p 120      85      70.8
              p_digit desc+f+p 120     112      93.3
             type_mix desc+f+p 120     102      85.0
            df2_wrong   f/df/p 120      14      11.7
              f_digit   f/df/p 120      81      67.5
              p_digit   f/df/p 120     109      90.8
             type_mix   f/df/p 120     102      85.0
           oracle     outcome Freq
       detectable     flagged  306
     undetectable     flagged    0
       detectable not flagged    0
     undetectable not flagged  144

    PASS: factorial planted errors, errors = 0, oracle-detectable not flagged = 0, oracle-undetectable flagged = 0, flagged on f/df/p but not on all = 0, cells never flagged = 0

    == Regression family planted errors ==
             type       subset   n flagged % flagged
     med_indirect a/b/indirect 100     100       100
          b_digit          all 100     100       100
       df_wrong_k          all 100     100       100
          f_vs_r2          all 100      98        98
      lm_ci_bound          all 100     100       100
           med_ci          all 100     100       100
           med_df          all 100     100       100
     med_indirect          all 100     100       100
          p_digit          all 100      85        85
         se_digit          all 100     100       100
          t_digit          all 100      98        98
      lm_ci_bound   b/se/df/ci 100     100       100
           med_ci   b/se/df/ci 100     100       100
          b_digit       b/se/t 100      94        94
         se_digit       b/se/t 100      84        84
          t_digit       b/se/t 100      98        98
       df_wrong_k    n/df1/df2 100     100       100
       df_wrong_k    n/df2 + k 100     100       100
          f_vs_r2      r2/f/df 100      76        76
           med_df       t/df/p 100     100       100
          p_digit       t/df/p 100      85        85
           oracle     outcome Freq
       detectable     flagged 1037
     undetectable     flagged    0
       detectable not flagged    0
     undetectable not flagged   63

    PASS: regression planted errors, errors = 0, oracle-detectable not flagged = 0, oracle-undetectable flagged = 0, flagged on a narrow subset but not on all = 0, cells never flagged = 0

    == Cross-complete quantity planted errors ==
                       type            subset   n flagged % flagged
     factorial_partial_eta2               all 100     100       100
                  lm_adj_r2               all 100     100       100
                      med_f               all 100      92        92
                     med_r2               all 100      98        98
                  oneway_r2               all 100     100       100
             pearson_adj_r2               all 100     100       100
                 pearson_r2               all 100     100       100
               student_df_n               all 100     100       100
     factorial_partial_eta2 f/df/partial_eta2 100     100       100
                  oneway_r2           f/df/r2 100     100       100
               student_df_n              n/df 100     100       100
             pearson_adj_r2       n/r2/adj_r2 100     100       100
                 pearson_r2              r/r2 100     100       100
                  lm_adj_r2      r2/adj_r2/df 100     100       100
                      med_f           r2/f/df 100      92        92
                     med_r2           r2/f/df 100      98        98
           oracle     outcome Freq
       detectable     flagged  790
     undetectable     flagged    0
       detectable not flagged    0
     undetectable not flagged    8

    PASS: cross-complete planted errors, errors = 0, oracle-detectable not flagged = 0, oracle-undetectable flagged = 0, flagged on a narrow subset but not on all = 0, cells never flagged = 0

    PASS: all planted-error sections (t/r/F, chi-squared, factorial, regression, mediation and the cross-complete quantities)

## 5. Range exactness

Script: `inst/validation/check-range-exactness.R`. The implied ranges
that
[`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
gives for a missing number are exact against a brute-force oracle.

    script: inst/validation/check-range-exactness.R
    seed: 20261123, 20261125
    package: reprokit 0.1.0
    date: 2026-12-03
    R: R version 4.6.2 (2026-10-29)

                                                  relation boxes escaped_samples
                                       t_paired df_from_n    300               0
                             t_paired t_from_descriptives    278               0
                               t_paired p_from_t two.sided   300               0
                                    t_paired p_from_t less   300               0
                                 t_paired p_from_t greater   300               0
                  t_paired ci_lower_from_descriptives 0.90   300               0
                  t_paired ci_lower_from_descriptives 0.95   300               0
                  t_paired ci_lower_from_descriptives 0.99   300               0
                  t_paired ci_upper_from_descriptives 0.90   300               0
                  t_paired ci_upper_from_descriptives 0.95   300               0
                  t_paired ci_upper_from_descriptives 0.99   300               0
                          t_paired d_from_descriptives d_z   278               0
                         t_paired d_from_descriptives d_rm   278               0
                      t_paired d_av_from_descriptives d_av   286               0
                      t_paired d_av_from_descriptives g_av   286               0
                                   t_paired d_z_from_t d_z   300               0
                                 t_paired eta2_from_t eta2   300               0
                               t_paired eta2_from_t omega2   300               0
                                       t_paired r2_from_t    300               0
                                   t_paired omega2_from_t    300               0
                                    cor_pearson df_from_n    300               0
                                     cor_pearson t_from_r    176               0
                            cor_pearson p_from_t two.sided   300               0
                                 cor_pearson p_from_t less   300               0
                              cor_pearson p_from_t greater   300               0
                                    cor_pearson r2_from_r    300               0
                               cor_pearson adj_r2_from_r2    300               0
                          cor_pearson ci_lower_from_r 0.90   259               0
                          cor_pearson ci_lower_from_r 0.95   259               0
                          cor_pearson ci_lower_from_r 0.99   259               0
                          cor_pearson ci_upper_from_r 0.90   259               0
                          cor_pearson ci_upper_from_r 0.95   259               0
                          cor_pearson ci_upper_from_r 0.99   259               0
                           t_independent df_from_n student   300               0
                             t_independent df_from_n welch   291               0
                   t_independent df_from_n_student student   300               0
                 t_independent t_from_descriptives student   291               0
                   t_independent t_from_descriptives welch   291               0
                          t_independent p_from_t two.sided   300               0
                               t_independent p_from_t less   300               0
                            t_independent p_from_t greater   300               0
     t_independent ci_lower_from_descriptives 0.90+student   300               0
     t_independent ci_lower_from_descriptives 0.95+student   300               0
     t_independent ci_lower_from_descriptives 0.99+student   300               0
       t_independent ci_lower_from_descriptives 0.90+welch   291               0
       t_independent ci_lower_from_descriptives 0.95+welch   291               0
       t_independent ci_lower_from_descriptives 0.99+welch   291               0
     t_independent ci_upper_from_descriptives 0.90+student   300               0
     t_independent ci_upper_from_descriptives 0.95+student   300               0
     t_independent ci_upper_from_descriptives 0.99+student   300               0
       t_independent ci_upper_from_descriptives 0.90+welch   291               0
       t_independent ci_upper_from_descriptives 0.95+welch   291               0
       t_independent ci_upper_from_descriptives 0.99+welch   291               0
                  t_independent d_from_descriptives pooled   291               0
                t_independent d_from_descriptives hedges_g   291               0
                 t_independent d_from_descriptives average   291               0
               t_independent d_from_descriptives glass_sd1   278               0
               t_independent d_from_descriptives glass_sd2   285               0
                     t_independent d_from_t student+pooled   300               0
                   t_independent d_from_t student+hedges_g   300               0
                            t_independent eta2_from_t eta2   300               0
                          t_independent eta2_from_t omega2   300               0
                                  t_independent r2_from_t    300               0
                              t_independent omega2_from_t    300               0
                                   t_one_sample df_from_n    300               0
                         t_one_sample t_from_descriptives    277               0
                           t_one_sample p_from_t two.sided   300               0
                                t_one_sample p_from_t less   300               0
                             t_one_sample p_from_t greater   300               0
              t_one_sample ci_lower_from_descriptives 0.90   300               0
              t_one_sample ci_lower_from_descriptives 0.95   300               0
              t_one_sample ci_lower_from_descriptives 0.99   300               0
              t_one_sample ci_upper_from_descriptives 0.90   300               0
              t_one_sample ci_upper_from_descriptives 0.95   300               0
              t_one_sample ci_upper_from_descriptives 0.99   300               0
                    t_one_sample d_from_descriptives cohen   277               0
                 t_one_sample d_from_descriptives hedges_g   277               0
                               t_one_sample d_from_t cohen   300               0
                            t_one_sample d_from_t hedges_g   300               0
                             t_one_sample eta2_from_t eta2   300               0
                           t_one_sample eta2_from_t omega2   300               0
                                   t_one_sample r2_from_t    300               0
                               t_one_sample omega2_from_t    300               0
     skipped_not_finite
                      0
                     22
                      0
                      0
                      0
                      0
                      0
                      0
                      0
                      0
                      0
                     22
                     22
                     14
                     14
                      0
                      0
                      0
                      0
                      0
                      0
                    124
                      0
                      0
                      0
                      0
                      0
                     41
                     41
                     41
                     41
                     41
                     41
                      0
                      9
                      0
                      9
                      9
                      0
                      0
                      0
                      0
                      0
                      0
                      9
                      9
                      9
                      0
                      0
                      0
                      9
                      9
                      9
                      9
                      9
                      9
                     22
                     15
                      0
                      0
                      0
                      0
                      0
                      0
                      0
                     23
                      0
                      0
                      0
                      0
                      0
                      0
                      0
                      0
                      0
                     23
                     23
                      0
                      0
                      0
                      0
                      0
                      0

                                                case corner_only_upper true_upper
          t_from_descriptives (sd1 1.95-2.05, r .99)            15.762     15.851
                p_from_t two.sided (t = 0.00, df 19)             0.996      1.000
       df_from_n welch (n 5/6, sd 0.9-1.1 / 1.0-1.4)             8.987      9.000
     d_from_descriptives d_rm (sd1 1.95-2.05, r .99)             0.498      0.501
     scan_upper
         15.851
          1.000
          9.000
          0.501

    PASS: escaped samples = 0, named cases show corner-only < true = TRUE

    == One-way F range ==
                                        check   value
             random boxes with a finite range 3.0e+02
                boxes skipped (not evaluable) 0.0e+00
                    samples outside the range 0.0e+00
             max |exact - optimize()| SSb min 4.8e-16
     corner-only minimum F, overlapping means 3.3e-04
           exact minimum F, overlapping means 0.0e+00

    PASS: one-way F, escaped samples = 0, SSb min agrees with optimize() = TRUE, corner-only min > 0 and exact min = 0: TRUE

    == Cramer's V and Cohen's w ==
                                         check value
      max |range - chisq.test() V|, 200 tables     0
     max |range - chisq.test() w|, 200 vectors     0
                      random chi-squared boxes   600
                     samples outside the range     0

    PASS: V and w ranges, point from counts equals chisq.test() = TRUE, escaped samples = 0

    == Factorial ANOVA F and p ranges ==
     design effect df1 balanced type boxes skipped escaped upper_attained
        2x2      A   1     TRUE    -    60       0       0           TRUE
        2x2      A   1    FALSE  III    60       0       0           TRUE
        2x2      A   1    FALSE   II    60       0       0           TRUE
        2x2      A   1    FALSE    I    60       0       0           TRUE
        2x2      B   1     TRUE    -    60       0       0           TRUE
        2x2      B   1    FALSE  III    60       0       0           TRUE
        2x2      B   1    FALSE   II    60       0       0           TRUE
        2x2      B   1    FALSE    I    60       0       0           TRUE
        2x2     AB   1     TRUE    -    60       0       0           TRUE
        2x2     AB   1    FALSE    -    60       0       0           TRUE
        2x2     AB   1    FALSE    -    60       0       0           TRUE
        2x2     AB   1    FALSE    -    60       0       0           TRUE
        2x3      A   1     TRUE    -    60       0       0           TRUE
        2x3      A   1    FALSE  III    60       0       0           TRUE
        2x3      A   1    FALSE   II    60       0       0           TRUE
        2x3      A   1    FALSE    I    60       0       0           TRUE
        2x4      A   1     TRUE    -    60       0       0           TRUE
        2x4      A   1    FALSE  III    60       0       0           TRUE
        2x4      A   1    FALSE   II    60       0       0           TRUE
        2x4      A   1    FALSE    I    60       0       0           TRUE
        3x2      B   1     TRUE    -    60       0       0           TRUE
        3x2      B   1    FALSE  III    60       0       0           TRUE
        3x2      B   1    FALSE   II    60       0       0           TRUE
        3x2      B   1    FALSE    I    60       0       0           TRUE
        2x3      B   2     TRUE    -    60       0       0           TRUE
        2x3      B   2    FALSE  III     0      60       0           TRUE
        2x3      B   2    FALSE   II     0      60       0           TRUE
        2x3      B   2    FALSE    I     0      60       0           TRUE
        3x3      A   2     TRUE    -    60       0       0           TRUE
        3x3      A   2    FALSE  III     0      60       0           TRUE
        3x3      A   2    FALSE   II     0      60       0           TRUE
        3x3      A   2    FALSE    I     0      60       0           TRUE
        3x4      B   3     TRUE    -    60       0       0           TRUE
        3x4      B   3    FALSE  III     0      60       0           TRUE
        3x4      B   3    FALSE   II     0      60       0           TRUE
        3x4      B   3    FALSE    I     0      60       0           TRUE
     worst_lower_gap worst_upper_gap
               0.196           1.000
               0.165           1.000
               0.171           0.742
               0.169           0.742
               0.157           1.000
               0.162           1.000
               0.146           1.000
               0.142           1.000
               0.173           0.721
               0.208           0.705
               0.166           0.752
               0.160           1.000
               0.214           1.000
               0.214           0.860
               0.222           1.000
               0.183           0.822
               0.222           0.881
               0.248           0.899
               0.227           0.894
               0.225           0.876
               0.210           0.821
               0.215           0.775
               0.234           0.783
               0.196           0.807
               0.208           1.000
               0.000           0.000
               0.000           0.000
               0.000           0.000
               0.275           1.000
               0.000           0.000
               0.000           0.000
               0.000           0.000
               0.286           0.891
               0.000           0.000
               0.000           0.000
               0.000           0.000
    no-exact-range cases (interaction with df1 > 1, unbalanced df1 > 1) unbounded: TRUE

    PASS: factorial ranges, escaped samples = 0, F upper bound attained at a vertex = TRUE, sampled minimum within 50% of the width of the lower bound = TRUE, others unbounded = TRUE

    == Regression family ranges ==
                 relation variant boxes skipped escaped vertex_mismatch
            t_from_b_se:x       -   191       9       0               0
     ci_lower_from_b_se:x    0.90   200       0       0               0
     ci_lower_from_b_se:x    0.95   200       0       0               0
     ci_lower_from_b_se:x    0.99   200       0       0               0
     ci_upper_from_b_se:x    0.90   200       0       0               0
     ci_upper_from_b_se:x    0.95   200       0       0               0
     ci_upper_from_b_se:x    0.99   200       0       0               0
                f_from_r2  adj_r2   200       0       0               0
                f_from_r2      r2   200       0       0               0
                 r_from_b       -   200       0       0               0
               p_from_t:x       -   200       0       0              NA
    p from t on a box spanning t = 0: upper bound is 1 in 50 of 50 boxes; named case t in [-0.5, 0.7], df 20: corner-only upper = 0.6225, true upper = 1

    PASS: regression ranges, escaped draws = 0, vertex mismatches = 0, skipped boxes = 9

    == Cross-complete relation ranges ==
             handler              relation boxes finite escaped
        anova_oneway             r2_from_f   300    300       0
        anova_oneway         omega2_from_f   300    300       0
     anova_factorial   partial_eta2_from_f   300    300       0
     anova_factorial partial_omega2_from_f   300    300       0
         lm_multiple        adj_r2_from_r2   300    300       0

    PASS: cross-complete ranges, escaped draws = 0, relations with no finite box = 0

    PASS: all range-exactness sections (cores: 6, runtime 6.1 min)

## 6. Agreement with statcheck

Script: `inst/validation/check-statcheck.R`. On the results statcheck
can parse,
[`check_reported()`](https://dm-k1.github.io/reprokit/reference/check_reported.md)
agrees with statcheck, and every disagreement is explained.

    script: inst/validation/check-statcheck.R
    seed: 20261124
    package: reprokit 0.1.0
    date: 2026-12-03
    R: R version 4.6.2 (2026-10-29)

    statcheck 1.6.1 - strings: 3682  unparsed by statcheck: 0 

    2 x 2 per group: rows = statcheck, columns = check_reported (planted and correct strings)

    t_paired
             check_reported
    statcheck consistent inconsistent
        error         45          178
        ok           407            0

    t_independent_student
             check_reported
    statcheck consistent inconsistent
        error         46          165
        ok           419            0

    t_independent_welch
             check_reported
    statcheck consistent inconsistent
        error         59          189
        ok           382            0

    t_one_sample
             check_reported
    statcheck consistent inconsistent
        error         40          187
        ok           403            0

    cor_pearson
             check_reported
    statcheck consistent inconsistent
        error         42          137
        ok           406            0

    cor_pearson_r
             check_reported
    statcheck consistent inconsistent
        error         42          178
        ok           357            0

    r(df), p strings passed as r, df, p (n implied from df): level 0 (not checkable) for 0 of 577 

    Correct papers only: check_reported inconsistent / statcheck error, of n
                     group   n check_reported statcheck
               cor_pearson 360              0         0
             cor_pearson_r 328              0         1
     t_independent_student 360              0         0
       t_independent_welch 360              0        11
              t_one_sample 360              0         0
                  t_paired 360              0         1

    Disagreements by category (statcheck error & check_reported consistent, or the reverse)
                     group   category Freq
               cor_pearson one-tailed   42
             cor_pearson_r one-tailed   41
     t_independent_student one-tailed   46
       t_independent_welch one-tailed   47
              t_one_sample one-tailed   40
                  t_paired one-tailed   43
             cor_pearson_r r-rounding    1
                  t_paired t-rounding    2
       t_independent_welch   welch-df   12

    The t-rounding and one-tailed categories by group, truth and planted type (a real miss hiding in a category would show as an unexpected type)
       category                 group   truth       type Freq
     one-tailed              t_paired planted df_wrong_n    1
     t-rounding              t_paired planted df_wrong_n    1
     r-rounding         cor_pearson_r correct       none    1
     t-rounding              t_paired correct       none    1
     one-tailed           cor_pearson planted one_tailed   41
     one-tailed         cor_pearson_r planted one_tailed   39
     one-tailed t_independent_student planted one_tailed   42
     one-tailed   t_independent_welch planted one_tailed   44
     one-tailed          t_one_sample planted one_tailed   40
     one-tailed              t_paired planted one_tailed   42
     one-tailed           cor_pearson planted    p_digit    1
     one-tailed         cor_pearson_r planted    p_digit    1
     one-tailed t_independent_student planted    p_digit    1
     one-tailed   t_independent_welch planted    p_digit    3
     one-tailed         cor_pearson_r planted    r_digit    1
     one-tailed t_independent_student planted    t_digit    1
     one-tailed t_independent_student planted transposed    2
    planted one_tailed strings: statcheck error 266 of 266 ; check_reported inconsistent 18 
    one-tailed category: 259 cases, of which decision / df_wrong_n errors: 1 (limit 10%: 25)

    One example per category and group (text; truth/type; verdicts)
      [one-tailed | t_paired] t(5) = -0.63, p = .279  (planted/one_tailed) statcheck=error check_reported=consistent
      [t-rounding | t_paired] t(3) = -0.00, p = .999  (correct/none) statcheck=error check_reported=consistent
      [one-tailed | t_independent_student] t(22) = 0.06, p = .476  (planted/one_tailed) statcheck=error check_reported=consistent
      [one-tailed | t_independent_welch] t(3.48) = 2.10, p = .057  (planted/one_tailed) statcheck=error check_reported=consistent
      [welch-df | t_independent_welch] t(2.7) = -2.72, p = .083  (correct/none) statcheck=error check_reported=consistent
      [one-tailed | t_one_sample] t(7) = 3.17, p = .008  (planted/one_tailed) statcheck=error check_reported=consistent
      [one-tailed | cor_pearson] t(18) = 1.84, p = .041  (planted/one_tailed) statcheck=error check_reported=consistent
      [one-tailed | cor_pearson_r] r(18) = .398, p = .041  (planted/one_tailed) statcheck=error check_reported=consistent
      [r-rounding | cor_pearson_r] r(18) = -.00, p = .996  (correct/none) statcheck=error check_reported=consistent

    check_reported flags, statcheck does not: 0  of which not oracle-detectable: 0 
    runtime (min): 0.5 
    PASS: check_reported false positives = 0, errors = 0, unexplained statcheck-only errors = 0, check-only flags not oracle-detectable = 0, gross errors inside the one-tailed category = 1

## What is not validated here

Refusals (invalid input, and
[`appendix()`](https://dm-k1.github.io/reprokit/reference/appendix.md)
when summaries do not suffice, stop with class `reprokit_impossible`)
and each check rule’s behaviour on a known-bad and a known-good input
are covered by the package’s unit tests (`tests/testthat/`), not by
these scripts. The disclosure check is tested there too, for every
handler: a flagged case drops the
[`sufficient_stats()`](https://dm-k1.github.io/reprokit/reference/sufficient_stats.md)
verdict to `summaries_insufficient`, a clean case is unaffected, zero
counts are not flagged, and the appendix names what was checked.
