# Extracted from test-engine-ranges-implied.R:65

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
