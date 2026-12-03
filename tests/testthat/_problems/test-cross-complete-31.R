# Extracted from test-cross-complete.R:31

# prequel ----------------------------------------------------------------------
status_of <- function(res, quantity) res$numbers$status[res$numbers$quantity == quantity]

# test -------------------------------------------------------------------------
fine <- check_reported("pearson", n = "32", r = "0.40", r2 = "0.16")
expect_true(fine$consistent)
expect_equal(status_of(fine, "r2"), "verified")
adj <- check_reported("pearson", n = "32", r2 = "0.16", adj_r2 = "0.13")
expect_true(adj$consistent)
expect_equal(status_of(adj, "adj_r2"), "verified")
