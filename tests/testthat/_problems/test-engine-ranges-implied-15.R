# Extracted from test-engine-ranges-implied.R:15

# prequel ----------------------------------------------------------------------
pearson_apa <- function() {
  paper <- paper_pearson() # nolint: object_usage_linter
  paper[c("r", "df", "p", "ci_lower", "ci_upper")]
}

# test -------------------------------------------------------------------------
checked <- run_check("pearson", pearson_apa()[c("r", "df", "p")])
expect_true(checked$consistent)
expect_true(checked$checked)
expect_equal(checked$level, 3L)
expect_false(any(checked$numbers$status == "inconsistent"))
expect_equal(status_of(checked, "p"), "verified")
