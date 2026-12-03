# Extracted from test-handler-chisq-checks.R:58

# prequel ----------------------------------------------------------------------
tab22 <- function() matrix(c("30", "10", "20", "40"), 2)

# test -------------------------------------------------------------------------
n <- c("14", "7", "11")
r <- check_reported(test = "gof", n = n, chisq = "2.31", df = "2", p = ".32")
expect_identical(r$handler, "chisq_gof")
expect_true(r$consistent)
