# Extracted from test-engine-ranges-implied.R:44

# prequel ----------------------------------------------------------------------
pearson_apa <- function() {
  paper <- paper_pearson() # nolint: object_usage_linter
  paper[c("r", "df", "p", "ci_lower", "ci_upper")]
}

# test -------------------------------------------------------------------------
checked <- run_check("pearson", pearson_apa()[c("r", "df", "p")])
expect_false("df_from_n" %in% checked$relations$relation)
expect_false(any(checked$relations$checked & checked$relations$output == "df"))
expect_false(any(grepl("df_from_n", checked$numbers$checked_against)))
