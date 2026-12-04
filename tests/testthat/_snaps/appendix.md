# the paired appendix matches t.test()

    Code
      print(appendix(paired_stats(), sharing_reason = sharing, choices = list(
        convention = "d_z")))
    Output
      ## Appendix: sufficient statistics for the paired-samples t-test
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      |  | drug1 | drug2 |
      | --- | --- | --- |
      | M | 0.75 | 2.33 |
      | SD | 1.79 | 2.00 |
      
      n = 10
      
      | Result | Value |
      | --- | --- |
      | t(9) | -4.06 |
      | p | .003 |
      | d, d_z (SD of the differences) | -1.28 |
      | 95% CI of the mean difference (drug1 - drug2) | [-2.46, -0.70] |
      
      ### B. Numbers APA does not require that the result needs
      
      | Number | Value | Why it is needed |
      | --- | --- | --- |
      | r between drug1 and drug2 | .7952 | APA does not require this; the SD of the differences depends on the correlation between conditions; per-condition M and SD do not determine it |
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Tails | two-sided |
      | Confidence level | 95% |
      | Effect-size convention | d_z (SD of the differences) (declaring it is a reprokit rule; APA does not require it) |
      | Direction of the difference | drug1 minus drug2 |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (6 verified, 4 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "paired",
        n = "10",
        m = c(drug1 = "0.75", drug2 = "2.33"),
        sd = c(drug1 = "1.79", drug2 = "2.00"),
        t = "-4.06",
        df = "9",
        p = ".003",
        d = c(drug1 = "-1.28"),
        ci_lower = "-2.46",
        ci_upper = "-0.70",
        r = ".7952",
        mu = 0,
        variants = c("two.sided", "0.95", "d_z")
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - checking the distribution and outliers of the differences
      - nonparametric or robust alternatives
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: sample size only (no groups or cells; no individual values stored). This lowers the risk of identifying a participant; it does not remove it.

# the one-sample appendix is stable

    Code
      print(appendix(s, sharing_reason = sharing, choices = list(convention = "cohen")))
    Output
      ## Appendix: sufficient statistics for the one-sample t-test
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      | n | M | SD |
      | --- | --- | --- |
      | 20 | 1.54 | 2.02 |
      
      | Result | Value |
      | --- | --- |
      | t(19) | 2.30 |
      | p | .033 |
      | d, Cohen's d | 0.52 |
      | 95% CI of the mean (test value mu = 0.5) | [0.60, 2.48] |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Tails | two-sided |
      | Confidence level | 95% |
      | Effect-size convention | Cohen's d (declaring it is a reprokit rule; APA does not require it) |
      | Test value mu | 0.5 |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (6 verified, 3 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "one_sample",
        n = "20",
        m = "1.54",
        sd = "2.02",
        t = "2.30",
        df = "19",
        p = ".033",
        d = "0.52",
        ci_lower = "0.60",
        ci_upper = "2.48",
        mu = 0.5,
        variants = c("two.sided", "0.95", "cohen")
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - checking the distribution and outliers
      - nonparametric or robust alternatives
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: sample size only (no groups or cells; no individual values stored). This lowers the risk of identifying a participant; it does not remove it.

# the independent-samples appendix is stable

    Code
      print(appendix(s, sharing_reason = sharing, choices = list(convention = "pooled")))
    Output
      ## Appendix: sufficient statistics for the independent-samples t-test
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      |  | group 1 | group 2 |
      | --- | --- | --- |
      | n | 10 | 10 |
      | M | 0.75 | 2.33 |
      | SD | 1.79 | 2.00 |
      
      | Result | Value |
      | --- | --- |
      | t(17.78) | -1.86 |
      | p | .079 |
      | d, Cohen's d (pooled SD) | -0.83 |
      | 95% CI of the mean difference (group 1 - group 2) | [-3.37, 0.21] |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Tails | two-sided |
      | Confidence level | 95% |
      | Test | Welch's t |
      | Effect-size convention | Cohen's d (pooled SD) (declaring it is a reprokit rule; APA does not require it) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (6 verified, 3 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "welch",
        n = c("10", "10"),
        m = structure(c("1" = "0.75", "2" = "2.33"), dim = 2L, dimnames = list(c("1", "2"))),
        sd = structure(c("1" = "1.79", "2" = "2.00"), dim = 2L, dimnames = list(c("1", "2"))),
        t = "-1.86",
        df = "17.78",
        p = ".079",
        d = c("1" = "-0.83"),
        ci_lower = "-3.37",
        ci_upper = "0.21",
        variants = c("two.sided", "0.95", "pooled", "welch")
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - checking the distribution and outliers within each group
      - nonparametric or robust alternatives
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: group sizes. This lowers the risk of identifying a participant; it does not remove it.

# the Pearson appendix is stable

    Code
      print(appendix(s, sharing_reason = sharing))
    Output
      ## Appendix: sufficient statistics for the Pearson correlation test
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      |  | mpg | wt |
      | --- | --- | --- |
      | M | 20.09 | 3.22 |
      | SD | 6.03 | 0.98 |
      
      n = 32
      
      | Result | Value |
      | --- | --- |
      | r(30) | -.87 |
      | p | < .001 |
      | 95% CI of r | [-.93, -.74] |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Tails | two-sided |
      | Confidence level | 95% |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      M, SD per variable (r does not depend on them)
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (4 verified, 2 coherent, 2 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "pearson",
        n = "32",
        r = "-.87",
        df = "30",
        p = "< .001",
        ci_lower = "-.93",
        ci_upper = "-.74",
        variants = c("two.sided", "0.95")
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - checking the scatterplot for outliers and non-linearity
      - Spearman, Kendall or robust alternatives
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: sample size only (no groups or cells; no individual values stored). This lowers the risk of identifying a participant; it does not remove it.

# the one-way appendix is stable

    Code
      print(appendix(s, sharing_reason = sharing, choices = list(convention = "eta2")))
    Output
      ## Appendix: sufficient statistics for the one-way ANOVA
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      |  | ctrl | trt1 | trt2 |
      | --- | --- | --- | --- |
      | n | 10 | 10 | 10 |
      | M | 5.03 | 4.66 | 5.53 |
      | SD | 0.58 | 0.79 | 0.44 |
      
      | Result | Value |
      | --- | --- |
      | F(2, 27) | 4.85 |
      | p | .016 |
      | η², eta squared | .26 |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Effect-size convention | eta squared (declaring it is a reprokit rule; APA does not require it) |
      | Variance assumption | equal variances (classical F test, not Welch's) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (5 verified, 3 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "oneway",
        n = c("10", "10", "10"),
        m = structure(c(ctrl = "5.03", trt1 = "4.66", trt2 = "5.53"), dim = 3L, dimnames = list(c("ctrl", "trt1", "trt2"))),
        sd = structure(c(ctrl = "0.58", trt1 = "0.79", trt2 = "0.44"), dim = 3L, dimnames = list(c("ctrl", "trt1", "trt2"))),
        f = "4.85",
        df1 = "2",
        df2 = "27",
        p = ".016",
        eta2 = ".26",
        variants = "eta2"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - checking the distribution and outliers within each group
      - checking equal variances beyond the group SDs
      - post-hoc comparisons that need the raw data or the error term of a model
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: group sizes. This lowers the risk of identifying a participant; it does not remove it.

# the chi-squared independence appendix is stable

    Code
      print(appendix(s, sharing_reason = sharing))
    Output
      ## Appendix: sufficient statistics for the chi-squared test of independence
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      | Admit \ Gender | Male | Female |
      | --- | --- | --- |
      | Admitted | 1198 | 557 |
      | Rejected | 1493 | 1278 |
      
      | Result | Value |
      | --- | --- |
      | χ²(1) | 91.61 |
      | p | < .001 |
      | N | 4526 |
      | Cramér's V | .14 |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Test | Yates' continuity correction |
      | Effect-size convention | Cramér's V (declaring it is a reprokit rule; APA does not require it) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (5 verified, 1 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "chisq",
        n = matrix(c("1198", "1493", "557", "1278"), nrow = 2),
        chisq = "91.61",
        df = "1",
        p = "< .001",
        n_total = "4526",
        v = ".14",
        variants = "v"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - checking that the expected counts are large enough for the chi-squared approximation (expected counts below 5; reprokit does not test this)
      - exact, Fisher or Monte Carlo alternatives for sparse tables
      - any variable other than the ones in the table
      
      **Disclosure check.** No summary rests on fewer than 1 cases, and n is at least 2. Checked: cell counts (a count above 0 and below 1 is flagged; zeros are not). This lowers the risk of identifying a participant; it does not remove it.

# the chi-squared goodness-of-fit appendix is stable

    Code
      print(appendix(s, sharing_reason = sharing))
    Output
      ## Appendix: sufficient statistics for the chi-squared goodness of fit
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      | cyl | 4 | 6 | 8 |
      | --- | --- | --- | --- |
      | n | 11 | 7 | 14 |
      
      | Result | Value |
      | --- | --- |
      | χ²(2) | 2.31 |
      | p | .315 |
      | N | 32 |
      
      ### B. Numbers APA does not require that the result needs
      
      | Number | Value | Why it is needed |
      | --- | --- | --- |
      | H0 proportions | 0.3333, 0.3333, 0.3333 | APA does not require this; the expected counts depend on them; not needed when they are equal |
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Effect-size convention | Cohen's w (declaring it is a reprokit rule; APA does not require it) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (2 verified, 1 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "gof",
        n = c("11", "7", "14"),
        df = "2",
        n_total = "32",
        dims = 3L,
        p0 = TRUE,
        variants = "w"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - checking that the expected counts are large enough for the chi-squared approximation (expected counts below 5; reprokit does not test this)
      - exact, Fisher or Monte Carlo alternatives for sparse tables
      - any variable other than the ones in the table
      
      **Disclosure check.** No summary rests on fewer than 1 cases, and n is at least 2. Checked: category counts (a count above 0 and below 1 is flagged; zeros are not). This lowers the risk of identifying a participant; it does not remove it.

# the factorial appendix is stable: balanced, then unbalanced with and without the SS type

    Code
      print(appendix(s, sharing_reason = sharing, choices = list(convention = "partial_eta2")))
    Output
      ## Appendix: sufficient statistics for the factorial ANOVA, two factors
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      | supp | dose | n | M | SD |
      | --- | --- | --- | --- | --- |
      | OJ | 0.5 | 10 | 13.23 | 4.46 |
      | VC | 0.5 | 10 | 7.98 | 2.75 |
      | OJ | 1 | 10 | 22.70 | 3.91 |
      | VC | 1 | 10 | 16.77 | 2.52 |
      | OJ | 2 | 10 | 26.06 | 2.66 |
      | VC | 2 | 10 | 26.14 | 4.80 |
      
      | Effect | F(df1, df2) | p | partial eta squared |
      | --- | --- | --- | --- |
      | supp | F(1, 54) = 15.57 | < .001 | .22 |
      | dose | F(2, 54) = 92.00 | < .001 | .77 |
      | supp × dose | F(2, 54) = 4.11 | .022 | .13 |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | SS type | not needed (balanced design: all types agree) |
      | Effect-size convention | partial eta squared (declaring it is a reprokit rule; APA does not require it) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (11 verified, 7 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "factorial",
        n = matrix(c("10", "10", "10", "10", "10", "10"), nrow = 2),
        m = matrix(c("13.23", "7.98", "22.70", "16.77", "26.06", "26.14"), nrow = 2),
        sd = matrix(c("4.46", "2.75", "3.91", "2.52", "2.66", "4.80"), nrow = 2),
        f = "15.57",
        df1 = "1",
        df2 = "54",
        p = "< .001",
        partial_eta2 = ".22",
        dims = 2:3,
        effect = "A",
        variants = "partial_eta2"
      )
      check_reported(
        test = "factorial",
        n = matrix(c("10", "10", "10", "10", "10", "10"), nrow = 2),
        m = matrix(c("13.23", "7.98", "22.70", "16.77", "26.06", "26.14"), nrow = 2),
        sd = matrix(c("4.46", "2.75", "3.91", "2.52", "2.66", "4.80"), nrow = 2),
        f = "92.00",
        df1 = "2",
        df2 = "54",
        p = "< .001",
        partial_eta2 = ".77",
        dims = 2:3,
        effect = "B",
        variants = "partial_eta2"
      )
      check_reported(
        test = "factorial",
        n = matrix(c("10", "10", "10", "10", "10", "10"), nrow = 2),
        m = matrix(c("13.23", "7.98", "22.70", "16.77", "26.06", "26.14"), nrow = 2),
        sd = matrix(c("4.46", "2.75", "3.91", "2.52", "2.66", "4.80"), nrow = 2),
        f = "4.11",
        df1 = "2",
        df2 = "54",
        p = ".022",
        partial_eta2 = ".13",
        dims = 2:3,
        effect = "AB",
        variants = "partial_eta2"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - equal variances assumed (pooled error term)
      - checking the distribution and outliers within each cell
      - simple effects, post-hoc comparisons and contrasts that need the raw data or an error term other than the pooled one
      - covariates and any factor other than the two in the model
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: cell sizes. This lowers the risk of identifying a participant; it does not remove it.

---

    Code
      print(appendix(su, sharing_reason = sharing))
    Output
      ## Appendix: sufficient statistics for the factorial ANOVA, two factors
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      | a | b | n | M | SD |
      | --- | --- | --- | --- | --- |
      | a1 | 1 | 8 | 9.95 | 1.45 |
      | a2 | 1 | 14 | 10.99 | 1.83 |
      | a1 | 2 | 20 | 11.33 | 2.03 |
      | a2 | 2 | 6 | 10.41 | 1.71 |
      | a1 | 3 | 12 | 12.30 | 2.26 |
      | a2 | 3 | 9 | 14.24 | 2.64 |
      
      | Effect | F(df1, df2) | p | effect size |
      | --- | --- | --- | --- |
      | a | F(1, 63) = 1.66 | .202 | not computed: declare the effect-size convention (block C) |
      | b | F(2, 63) = 11.20 | < .001 | not computed: declare the effect-size convention (block C) |
      | a × b | F(2, 63) = 2.48 | .092 | not computed: declare the effect-size convention (block C) |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | SS type | type III (reprokit default, not stated by the author) |
      | Effect-size convention | not declared (declaring it is a reprokit rule; APA does not require it) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (6 verified, 9 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "factorial",
        n = matrix(c("8", "14", "20", "6", "12", "9"), nrow = 2),
        m = matrix(c("9.95", "10.99", "11.33", "10.41", "12.30", "14.24"), nrow = 2),
        sd = matrix(c("1.45", "1.83", "2.03", "1.71", "2.26", "2.64"), nrow = 2),
        f = "1.66",
        df1 = "1",
        df2 = "63",
        p = ".202",
        dims = 2:3,
        effect = "A"
      )
      check_reported(
        test = "factorial",
        n = matrix(c("8", "14", "20", "6", "12", "9"), nrow = 2),
        m = matrix(c("9.95", "10.99", "11.33", "10.41", "12.30", "14.24"), nrow = 2),
        sd = matrix(c("1.45", "1.83", "2.03", "1.71", "2.26", "2.64"), nrow = 2),
        f = "11.20",
        df1 = "2",
        df2 = "63",
        p = "< .001",
        dims = 2:3,
        effect = "B"
      )
      check_reported(
        test = "factorial",
        n = matrix(c("8", "14", "20", "6", "12", "9"), nrow = 2),
        m = matrix(c("9.95", "10.99", "11.33", "10.41", "12.30", "14.24"), nrow = 2),
        sd = matrix(c("1.45", "1.83", "2.03", "1.71", "2.26", "2.64"), nrow = 2),
        f = "2.48",
        df1 = "2",
        df2 = "63",
        p = ".092",
        dims = 2:3,
        effect = "AB"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - equal variances assumed (pooled error term)
      - checking the distribution and outliers within each cell
      - simple effects, post-hoc comparisons and contrasts that need the raw data or an error term other than the pooled one
      - covariates and any factor other than the two in the model
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: cell sizes. This lowers the risk of identifying a participant; it does not remove it.

---

    Code
      print(appendix(su, sharing_reason = sharing, choices = list(ss_type = "II",
        convention = "partial_omega2")))
    Output
      ## Appendix: sufficient statistics for the factorial ANOVA, two factors
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      | a | b | n | M | SD |
      | --- | --- | --- | --- | --- |
      | a1 | 1 | 8 | 9.95 | 1.45 |
      | a2 | 1 | 14 | 10.99 | 1.83 |
      | a1 | 2 | 20 | 11.33 | 2.03 |
      | a2 | 2 | 6 | 10.41 | 1.71 |
      | a1 | 3 | 12 | 12.30 | 2.26 |
      | a2 | 3 | 9 | 14.24 | 2.64 |
      
      | Effect | F(df1, df2) | p | partial omega squared |
      | --- | --- | --- | --- |
      | a | F(1, 63) = 1.95 | .167 | .01 |
      | b | F(2, 63) = 9.64 | < .001 | .20 |
      | a × b | F(2, 63) = 2.48 | .092 | .04 |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | SS type | type II |
      | Effect-size convention | partial omega squared (declaring it is a reprokit rule; APA does not require it) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (7 verified, 11 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "factorial",
        n = matrix(c("8", "14", "20", "6", "12", "9"), nrow = 2),
        m = matrix(c("9.95", "10.99", "11.33", "10.41", "12.30", "14.24"), nrow = 2),
        sd = matrix(c("1.45", "1.83", "2.03", "1.71", "2.26", "2.64"), nrow = 2),
        f = "1.95",
        df1 = "1",
        df2 = "63",
        p = ".167",
        partial_omega2 = ".01",
        dims = 2:3,
        effect = "A",
        variants = "partial_omega2"
      )
      check_reported(
        test = "factorial",
        n = matrix(c("8", "14", "20", "6", "12", "9"), nrow = 2),
        m = matrix(c("9.95", "10.99", "11.33", "10.41", "12.30", "14.24"), nrow = 2),
        sd = matrix(c("1.45", "1.83", "2.03", "1.71", "2.26", "2.64"), nrow = 2),
        f = "9.64",
        df1 = "2",
        df2 = "63",
        p = "< .001",
        partial_omega2 = ".20",
        dims = 2:3,
        effect = "B",
        variants = "partial_omega2"
      )
      check_reported(
        test = "factorial",
        n = matrix(c("8", "14", "20", "6", "12", "9"), nrow = 2),
        m = matrix(c("9.95", "10.99", "11.33", "10.41", "12.30", "14.24"), nrow = 2),
        sd = matrix(c("1.45", "1.83", "2.03", "1.71", "2.26", "2.64"), nrow = 2),
        f = "2.48",
        df1 = "2",
        df2 = "63",
        p = ".092",
        partial_omega2 = ".04",
        dims = 2:3,
        effect = "AB",
        variants = "partial_omega2"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - equal variances assumed (pooled error term)
      - checking the distribution and outliers within each cell
      - simple effects, post-hoc comparisons and contrasts that need the raw data or an error term other than the pooled one
      - covariates and any factor other than the two in the model
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: cell sizes. This lowers the risk of identifying a participant; it does not remove it.

# the regression-family appendices are stable

    Code
      print(appendix(sufficient_stats(lm(mpg ~ wt, mt)), sharing_reason = sharing))
    Output
      ## Appendix: sufficient statistics for the simple regression
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      n = 32
      
      | Variable | M | SD |
      | --- | --- | --- |
      | wt | 3.22 | 0.98 |
      | mpg (outcome) | 20.09 | 6.03 |
      
      Correlations of the model columns and the outcome:
      
      |  | wt | mpg (outcome) |
      | --- | --- | --- |
      | wt | 1.00 | -.87 |
      | mpg (outcome) | -.87 | 1.00 |
      
      | Coefficient | b | SE | t | p |
      | --- | --- | --- | --- | --- |
      | (Intercept) | 37.29 | 1.88 | 19.86 | < .001 |
      | wt | -5.34 | 0.56 | -9.56 | < .001 |
      
      df = 30 for every coefficient. Each coefficient's confidence interval is b ± t(df) × SE at the level the paper states.
      
      | Model | Value |
      | --- | --- |
      | R² | .75 |
      | Adjusted R² | .74 |
      | F(1, 30) | 91.38 |
      | p (model) | < .001 |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Confidence level | not declared |
      | Effect-size convention | not declared (declaring it is a reprokit rule; APA does not require it) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (2 verified, 12 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "lm_simple",
        b = "-5.34",
        se = "0.56",
        t = "-9.56",
        p = "< .001",
        df2 = "30",
        r2 = ".75",
        adj_r2 = ".74",
        df1 = "1",
        f = "91.38",
        p_model = "< .001",
        n = "32",
        sd = c("0.98", "6.03"),
        r = "-.87"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - residual diagnostics (normality, outliers, influence)
      - refitting with other predictors or transformations
      - heteroscedasticity-robust standard errors
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: factor levels (unweighted rows in the fit), counts of 0/1 columns and their pairwise tables. This lowers the risk of identifying a participant; it does not remove it.

---

    Code
      print(appendix(sufficient_stats(lm(mpg ~ wt, mt)), sharing_reason = sharing,
      choices = list(level = "0.95", convention = "r2")))
    Output
      ## Appendix: sufficient statistics for the simple regression
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      n = 32
      
      | Variable | M | SD |
      | --- | --- | --- |
      | wt | 3.22 | 0.98 |
      | mpg (outcome) | 20.09 | 6.03 |
      
      Correlations of the model columns and the outcome:
      
      |  | wt | mpg (outcome) |
      | --- | --- | --- |
      | wt | 1.00 | -.87 |
      | mpg (outcome) | -.87 | 1.00 |
      
      | Coefficient | b | SE | t | p |
      | --- | --- | --- | --- | --- |
      | (Intercept) | 37.29 | 1.88 | 19.86 | < .001 |
      | wt | -5.34 | 0.56 | -9.56 | < .001 |
      
      df = 30 for every coefficient. Each coefficient's confidence interval is b ± t(df) × SE at the level the paper states.
      
      | Model | Value |
      | --- | --- |
      | R² | .75 |
      | Adjusted R² | .74 |
      | F(1, 30) | 91.38 |
      | p (model) | < .001 |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Confidence level | 95% |
      | Effect-size convention | R² (declaring it is a reprokit rule; APA does not require it) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (2 verified, 12 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "lm_simple",
        b = "-5.34",
        se = "0.56",
        t = "-9.56",
        p = "< .001",
        df2 = "30",
        r2 = ".75",
        adj_r2 = ".74",
        df1 = "1",
        f = "91.38",
        p_model = "< .001",
        n = "32",
        sd = c("0.98", "6.03"),
        r = "-.87",
        variants = "0.95"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - residual diagnostics (normality, outliers, influence)
      - refitting with other predictors or transformations
      - heteroscedasticity-robust standard errors
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: factor levels (unweighted rows in the fit), counts of 0/1 columns and their pairwise tables. This lowers the risk of identifying a participant; it does not remove it.

---

    Code
      print(appendix(sufficient_stats(lm(mpg ~ wt + hp + am, mt)), sharing_reason = sharing,
      choices = list(level = "0.99", convention = "adj_r2")))
    Output
      ## Appendix: sufficient statistics for the multiple regression
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      n = 32
      
      | Variable | M | SD |
      | --- | --- | --- |
      | wt | 3.22 | 0.98 |
      | hp | 146.69 | 68.56 |
      | am1 | 0.41 | 0.50 |
      | mpg (outcome) | 20.09 | 6.03 |
      
      Correlations of the model columns and the outcome:
      
      |  | wt | hp | am1 | mpg (outcome) |
      | --- | --- | --- | --- | --- |
      | wt | 1.00 | .66 | -.69 | -.87 |
      | hp | .66 | 1.00 | -.24 | -.78 |
      | am1 | -.69 | -.24 | 1.00 | .60 |
      | mpg (outcome) | -.87 | -.78 | .60 | 1.00 |
      
      | Coefficient | b | SE | t | p |
      | --- | --- | --- | --- | --- |
      | (Intercept) | 34.00 | 2.64 | 12.87 | < .001 |
      | wt | -2.88 | 0.90 | -3.18 | .004 |
      | hp | -0.04 | 0.01 | -3.90 | < .001 |
      | am1 | 2.08 | 1.38 | 1.51 | .141 |
      
      df = 28 for every coefficient. Each coefficient's confidence interval is b ± t(df) × SE at the level the paper states.
      
      | Model | Value |
      | --- | --- |
      | R² | .84 |
      | Adjusted R² | .82 |
      | F(3, 28) | 48.96 |
      | p (model) | < .001 |
      
      ### B. Numbers APA does not require that the result needs
      
      | Number | Value | Why it is needed |
      | --- | --- | --- |
      | the correlations | shown in block A | APA does not require this; coefficients depend on how the predictors overlap |
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Confidence level | 99% |
      | Effect-size convention | adjusted R² (declaring it is a reprokit rule; APA does not require it) |
      | Factor coding | am: contr.treatment |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (12 verified, 25 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "lm",
        b = c("(Intercept)" = "34.00", wt = "-2.88", hp = "-0.04", am1 = "2.08"),
        se = c("(Intercept)" = "2.64", wt = "0.90", hp = "0.01", am1 = "1.38"),
        t = c("(Intercept)" = "12.87", wt = "-3.18", hp = "-3.90", am1 = "1.51"),
        p = c("(Intercept)" = "< .001", wt = ".004", hp = "< .001", am1 = ".141"),
        df2 = "28",
        r2 = ".84",
        adj_r2 = ".82",
        df1 = "3",
        f = "48.96",
        p_model = "< .001",
        n = "32",
        sd = c(wt = "0.98", hp = "68.56", am1 = "0.50", "(response)" = "6.03"),
        m = c(wt = "3.22", hp = "146.69", am1 = "0.41", "(response)" = "20.09"),
        r = matrix(c("1.00", ".66", "-.69", "-.87", ".66", "1.00", "-.24", "-.78", "-.69", "-.24", "1.00", ".60", "-.87", "-.78", ".60", "1.00"), nrow = 4),
        variants = "0.99"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - residual diagnostics (normality, outliers, influence)
      - refitting with other predictors or transformations
      - heteroscedasticity-robust standard errors
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: factor levels (unweighted rows in the fit), counts of 0/1 columns and their pairwise tables. This lowers the risk of identifying a participant; it does not remove it.

---

    Code
      print(appendix(sufficient_stats(lm(mpg ~ wt * hp, mt)), sharing_reason = sharing,
      choices = list(level = 0.9, convention = "r2")))
    Output
      ## Appendix: sufficient statistics for the moderation
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      n = 32
      
      | Variable | M | SD |
      | --- | --- | --- |
      | wt | 3.22 | 0.98 |
      | hp | 146.69 | 68.56 |
      | wt:hp | 514.74 | 341.94 |
      | mpg (outcome) | 20.09 | 6.03 |
      
      Correlations of the model columns and the outcome:
      
      |  | wt | hp | wt:hp | mpg (outcome) |
      | --- | --- | --- | --- | --- |
      | wt | 1.00 | .66 | .86 | -.87 |
      | hp | .66 | 1.00 | .93 | -.78 |
      | wt:hp | .86 | .93 | 1.00 | -.84 |
      | mpg (outcome) | -.87 | -.78 | -.84 | 1.00 |
      
      | Coefficient | b | SE | t | p |
      | --- | --- | --- | --- | --- |
      | (Intercept) | 49.81 | 3.61 | 13.82 | < .001 |
      | wt | -8.22 | 1.27 | -6.47 | < .001 |
      | hp | -0.12 | 0.02 | -4.86 | < .001 |
      | wt:hp | 0.03 | 0.01 | 3.75 | < .001 |
      
      df = 28 for every coefficient. Each coefficient's confidence interval is b ± t(df) × SE at the level the paper states.
      
      | Model | Value |
      | --- | --- |
      | R² | .88 |
      | Adjusted R² | .87 |
      | F(3, 28) | 71.66 |
      | p (model) | < .001 |
      
      ### B. Numbers APA does not require that the result needs
      
      | Number | Value | Why it is needed |
      | --- | --- | --- |
      | the correlations | shown in block A | APA does not require this; coefficients depend on how the predictors overlap |
      | the X·Z moments | shown in block A | APA does not require this; cannot be derived from X and Z summaries |
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Confidence level | 90% |
      | Effect-size convention | R² (declaring it is a reprokit rule; APA does not require it) |
      | Centering | as analysed |
      | Coding | no factor predictors |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (12 verified, 25 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "lm_moderation",
        b = c("(Intercept)" = "49.81", wt = "-8.22", hp = "-0.12", "wt:hp" = "0.03"),
        se = c("(Intercept)" = "3.61", wt = "1.27", hp = "0.02", "wt:hp" = "0.01"),
        t = c("(Intercept)" = "13.82", wt = "-6.47", hp = "-4.86", "wt:hp" = "3.75"),
        p = c("(Intercept)" = "< .001", wt = "< .001", hp = "< .001", "wt:hp" = "< .001"),
        df2 = "28",
        r2 = ".88",
        adj_r2 = ".87",
        df1 = "3",
        f = "71.66",
        p_model = "< .001",
        n = "32",
        sd = c(wt = "0.98", hp = "68.56", "wt:hp" = "341.94", "(response)" = "6.03"),
        m = c(wt = "3.22", hp = "146.69", "wt:hp" = "514.74", "(response)" = "20.09"),
        r = matrix(c("1.00", ".66", ".86", "-.87", ".66", "1.00", ".93", "-.78", ".86", ".93", "1.00", "-.84", "-.87", "-.78", "-.84", "1.00"), nrow = 4),
        variants = "0.90"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - residual diagnostics (normality, outliers, influence)
      - refitting with other predictors or transformations
      - heteroscedasticity-robust standard errors
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: factor levels (unweighted rows in the fit), counts of 0/1 columns and their pairwise tables. This lowers the risk of identifying a participant; it does not remove it.

---

    Code
      print(appendix(sufficient_stats(mpg ~ wt, data = mt, test = "mediation",
      mediator = "hp"), sharing_reason = sharing, choices = list(level = "0.95")))
    Output
      ## Appendix: sufficient statistics for the simple mediation
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      n = 32
      
      | Variable | M | SD |
      | --- | --- | --- |
      | wt (X) | 3.22 | 0.98 |
      | hp (M) | 146.69 | 68.56 |
      | mpg (Y) | 20.09 | 6.03 |
      
      Correlations of X, M and Y:
      
      |  | wt | hp | mpg |
      | --- | --- | --- | --- |
      | wt | 1.00 | .66 | -.87 |
      | hp | .66 | 1.00 | -.78 |
      | mpg | -.87 | -.78 | 1.00 |
      
      Indirect effect a·b (computed from the stored summaries): -1.4666. Its confidence interval is not reproducible from summaries (block D).
      
      | Path | b | SE | t | df | p |
      | --- | --- | --- | --- | --- | --- |
      | a (X to M) | 46.16 | 9.63 | 4.80 | 30 | < .001 |
      | b (M to Y, X held constant) | -0.03 | 0.01 | -3.52 | 29 | .001 |
      | c (X to Y) | -5.34 | 0.56 | -9.56 | 30 | < .001 |
      | c' (X to Y, M held constant) | -3.88 | 0.63 | -6.13 | 29 | < .001 |
      
      
      ### B. Numbers APA does not require that the result needs
      
      | Number | Value | Why it is needed |
      | --- | --- | --- |
      | the correlations | shown in block A | APA does not require this; the paths b and c′ depend on how X and M overlap; the means and SDs do not determine it |
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Confidence level | 95% |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      the CI of a·b (inferred by bootstrap, which resamples cases; summaries cannot)
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (21 verified, 10 coherent, 2 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "mediation",
        b = c(a = "46.16", b = "-0.03", c = "-5.34", c_prime = "-3.88"),
        se = c(a = "9.63", b = "0.01", c = "0.56", c_prime = "0.63"),
        t = c(a = "4.80", b = "-3.52", c = "-9.56", c_prime = "-6.13"),
        p = c(a = "< .001", b = ".001", c = "< .001", c_prime = "< .001"),
        df = c(a = "30", b = "29", c = "30", c_prime = "29"),
        n = "32",
        indirect = "-1.4666",
        m = c(wt = "3.22", hp = "146.69", mpg = "20.09"),
        sd = c(wt = "0.98", hp = "68.56", mpg = "6.03"),
        r = matrix(c("1.00", ".66", "-.87", ".66", "1.00", "-.78", "-.87", "-.78", "1.00"), nrow = 3),
        variants = "0.95"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - the bootstrap (or Monte Carlo) confidence interval of the indirect effect a*b
      - residual diagnostics (normality, outliers, influence)
      - refitting with covariates, other mediators or transformations
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: sample size only (no groups or cells; no individual values stored). This lowers the risk of identifying a participant; it does not remove it.

# an undeclared effect-size convention is shown as not declared (one-way ANOVA)

    Code
      print(appendix(s, sharing_reason = sharing))
    Output
      ## Appendix: sufficient statistics for the one-way ANOVA
      
      The APA Publication Manual (7th ed.) asks for "sufficient information to help readers fully understand the analyses conducted" (S3.7) and for data that "allow readers to confirm the basic reported analyses" (S6.43). When that set is extensive, "the information could be supplied in a supplementary data set or an appendix" (S3.7). This is that appendix.
      
      ### A. The numbers APA style asks for
      
      |  | ctrl | trt1 | trt2 |
      | --- | --- | --- | --- |
      | n | 10 | 10 | 10 |
      | M | 5.03 | 4.66 | 5.53 |
      | SD | 0.58 | 0.79 | 0.44 |
      
      | Result | Value |
      | --- | --- |
      | F(2, 27) | 4.85 |
      | p | .016 |
      | η², convention not declared | .26 |
      
      ### B. Numbers APA does not require that the result needs
      
      None: the APA numbers in block A determine the result.
      
      ### C. Analysis choices
      
      | Choice | Answer |
      | --- | --- |
      | Effect-size convention | not declared (declaring it is a reprokit rule; APA does not require it) |
      | Variance assumption | equal variances (classical F test, not Welch's) |
      
      ### D. APA numbers a reader cannot check from these statistics
      
      None: every number in block A follows from blocks A and B.
      
      ### Check at the printed precision
      
      These numbers passed reprokit's `check_reported()` at the precision printed above (5 verified, 3 coherent, 0 not checkable). The call below runs the same check on the printed values.
      
      ```r
      check_reported(
        test = "oneway",
        n = c("10", "10", "10"),
        m = structure(c(ctrl = "5.03", trt1 = "4.66", trt2 = "5.53"), dim = 3L, dimnames = list(c("ctrl", "trt1", "trt2"))),
        sd = structure(c(ctrl = "0.58", trt1 = "0.79", trt2 = "0.44"), dim = 3L, dimnames = list(c("ctrl", "trt1", "trt2"))),
        f = "4.85",
        df1 = "2",
        df2 = "27",
        p = ".016",
        eta2 = ".26"
      )
      ```
      
      ### Raw data
      
      Reason for not sharing the raw data: Consent did not cover public sharing.
      
      **What readers lose compared with the raw data:**
      
      - checking the distribution and outliers within each group
      - checking equal variances beyond the group SDs
      - post-hoc comparisons that need the raw data or the error term of a model
      
      **Disclosure check.** No summary rests on fewer than 5 cases, and n is at least 10. Checked: group sizes. This lowers the risk of identifying a participant; it does not remove it.

