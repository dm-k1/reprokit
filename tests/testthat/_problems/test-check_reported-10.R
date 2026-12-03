# Extracted from test-check_reported.R:10

# test -------------------------------------------------------------------------
checked <- run_check("paired", paper_paired())
expect_s3_class(checked, "reprokit_check")
expect_true(checked$consistent)
expect_equal(checked$level, 3L)
expect_false(any(checked$numbers$status %in% c("inconsistent", "not checkable")))
expect_equal(status_of(checked, "t"), "verified")
expect_equal(status_of(checked, "p"), "coherent")
