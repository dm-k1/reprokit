# Extracted from test-check_reported.R:143

# test -------------------------------------------------------------------------
ok <- check_pearson(r = ".41", df = "28", p = ".024")
expect_equal(status_of(ok, "r"), "coherent")
expect_equal(status_of(ok, "p"), "verified")
