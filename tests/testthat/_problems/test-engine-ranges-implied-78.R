# Extracted from test-engine-ranges-implied.R:78

# prequel ----------------------------------------------------------------------
pearson_apa <- function() {
  paper <- paper_pearson() # nolint: object_usage_linter
  paper[c("r", "df", "p", "ci_lower", "ci_upper")]
}

# test -------------------------------------------------------------------------
paired <- paper_paired()
checked <- run_check("paired", paired[c("m", "sd", "r", "t", "df", "p")])
expect_true(checked$consistent)
expect_equal(checked$implied_inputs$n$lower, 10)
expect_equal(status_of(checked, "t"), "verified")
expect_false("df_from_n" %in% checked$relations$relation)
bad <- paired[c("m", "sd", "r", "t", "df", "p")]
bad$t <- "5.85"
expect_false(run_check("paired", bad)$consistent)
x <- datasets::sleep$extra[datasets::sleep$group == 1]
tt <- stats::t.test(x, mu = 0.5)
one <- check_reported(test = "one_sample", m = fixed(mean(x), 2), sd = fixed(sd(x), 2),
                        t = fixed(tt$statistic, 2), df = as.character(tt$parameter),
                        p = fixed(tt$p.value, 3), mu = 0.5)
expect_true(one$consistent)
expect_equal(one$implied_inputs$n$lower, 10)
expect_equal(status_of(one, "t"), "verified")
