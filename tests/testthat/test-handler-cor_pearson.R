test_that("Pearson is summaries insufficient: a verdict, no stored summaries", {
  s <- sufficient_stats(~ mpg + wt, data = mtcars, test = "pearson")
  expect_identical(s$verdict, "summaries_insufficient")
  expect_null(s$stats)
  expect_match(s$verdict_reason, "needs the raw data")
  expect_true(any(grepl("r itself", s$lost)))
  typed <- sufficient_stats("pearson", n = "32", r = "-.87")
  expect_identical(typed$verdict, "summaries_insufficient")
})

test_that("appendix() refuses a Pearson correlation", {
  s <- sufficient_stats(~ mpg + wt, data = mtcars, test = "pearson")
  expect_error(appendix(s, sharing_reason = "x"), class = "reprokit_impossible")
  expect_error(reproduce(s), class = "reprokit_impossible")
})

test_that("a formula other than `~ x + y` is refused", {
  expect_identical(sufficient_stats(mpg ~ wt, data = mtcars, test = "pearson")$verdict,
                   "summaries_insufficient")
  s <- sufficient_stats(~ mpg + wt + hp, data = mtcars, test = "pearson")
  expect_identical(s$verdict, "summaries_insufficient")
  expect_error(reproduce(s), class = "reprokit_impossible")
})

test_that("check_reported never errors or warns for |r| = 1", {
  for (r in c("1.00", "-1.00", "0.999")) {
    for (n in c("3", "4", "5", "10")) {
      expect_no_error(checked <- check_reported("pearson", r = r, n = n))
      expect_no_warning(check_reported("pearson", r = r, n = n))
      expect_s3_class(checked, "reprokit_check")
      expect_false(any(checked$numbers$status == "inconsistent"), info = paste(r, n))
      expect_output(print(checked))
    }
  }
  expect_no_warning(checked <- check_reported("pearson", r = "1.00", n = "10", t = "5.2",
                                              p = "< .001", df = "8"))
  expect_true(checked$consistent)
})

test_that("a Pearson report is coherent with the results at most, never verified", {
  checked <- check_pearson(n = "32", r = "-.868", df = "30", p = "< .001",
                           ci_lower = "-.934", ci_upper = "-.744")
  expect_true(checked$consistent)
  for (quantity in c("r", "p", "ci_lower", "ci_upper")) {
    expect_equal(status_of(checked, quantity), "coherent with the results", info = quantity)
  }
  expect_equal(checked$ceiling, paste0("Highest level from summaries: coherent with the ",
                                       "results. Verifying needs the raw data."))
})
