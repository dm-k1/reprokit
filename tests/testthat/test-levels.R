# Which level each family can reach from summaries, and the ceiling line that says so.

fmt <- function(x, digits) formatC(unname(x), format = "f", digits = digits)

test_that("independent t reaches verified and its ceiling is verified", {
  g <- split(datasets::sleep$extra, datasets::sleep$group)
  tt <- stats::t.test(g[[1L]], g[[2L]])
  checked <- check_reported("welch", n = c("10", "10"), m = fmt(vapply(g, mean, 0), 2),
                            sd = fmt(vapply(g, stats::sd, 0), 2), t = fmt(tt$statistic, 2),
                            df = fmt(tt$parameter, 2), p = fmt(tt$p.value, 3))
  for (quantity in c("t", "df", "p")) {
    expect_equal(status_of(checked, quantity), "verified", info = quantity)
  }
  expect_equal(checked$ceiling, "Highest level from summaries: verified")
  expect_output(print(checked), "Highest level from summaries: verified", fixed = TRUE)
})

test_that("the regression ceiling is coherent with the descriptives", {
  s <- summary(stats::lm(mpg ~ wt + hp, mtcars))
  d <- mtcars[c("wt", "hp", "mpg")]
  nm <- c("wt", "hp", "mpg (outcome)")
  r <- stats::cor(d)
  r[] <- fmt(r, 2)
  dimnames(r) <- list(nm, nm)
  checked <- check_reported("lm", r2 = fmt(s$r.squared, 2), n = "32",
                            m = stats::setNames(fmt(colMeans(d), 2), nm),
                            sd = stats::setNames(fmt(vapply(d, stats::sd, 0), 2), nm), r = r)
  expect_equal(status_of(checked, "r2"), "coherent with the descriptives")
  expect_equal(checked$ceiling, paste0("Highest level from summaries: coherent with the ",
                                       "descriptives. Verifying needs the raw data."))
})

test_that("the upgrade hint offers a correlation only up to coherent with the descriptives", {
  without_r <- check_reported("paired", n = "10", t = "-4.06", p = ".003")
  expect_equal(status_of(without_r, "t"), "coherent with the results")
  detail <- without_r$numbers$checked_against[without_r$numbers$quantity == "t"]
  expect_match(detail, "would make it coherent with the descriptives (needs m, sd, r)",
               fixed = TRUE)
  expect_false(grepl("would verify", detail, fixed = TRUE))
  # Pearson sits at its ceiling already: no route is offered.
  pearson <- check_reported("pearson", n = "32", r = "-.868", df = "30", p = "< .001")
  expect_false(any(grepl("would", pearson$numbers$checked_against, fixed = TRUE)))
})
