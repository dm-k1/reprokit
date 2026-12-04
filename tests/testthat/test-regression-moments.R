fixed_matrix <- function(m, digits = 2) {
  out <- m
  out[] <- formatC(m, format = "f", digits = digits)
  out
}
two <- function(x) formatC(x, format = "f", digits = 2)

# The printed descriptives of mpg ~ wt + hp on mtcars, named as the appendix names them.
lm_descriptives <- function(vars = c("wt", "hp")) {
  d <- mtcars[c(vars, "mpg")]
  nm <- c(vars, "mpg (outcome)")
  r <- stats::cor(d)
  dimnames(r) <- list(nm, nm)
  list(n = "32", m = stats::setNames(two(colMeans(d)), nm),
       sd = stats::setNames(two(vapply(d, stats::sd, numeric(1))), nm), r = fixed_matrix(r))
}

test_that("moment_fit reproduces summary(lm()) from the moments", {
  d <- mtcars[c("wt", "hp", "qsec", "mpg")]
  fit <- moment_fit(32, colMeans(d), vapply(d, stats::sd, numeric(1)), stats::cor(d))
  s <- summary(stats::lm(mpg ~ wt + hp + qsec, mtcars))
  expect_equal(fit$b, unname(stats::coef(s)[-1L, 1L]))
  expect_equal(fit$se, unname(stats::coef(s)[-1L, 2L]))
  expect_equal(fit$b0, stats::coef(s)[[1L, 1L]])
  expect_equal(fit$se0, stats::coef(s)[[1L, 2L]])
  expect_equal(c(fit$r2, fit$adj_r2), c(s$r.squared, s$adj.r.squared))
  expect_equal(fit$f, s$fstatistic[[1L]])
})

test_that("a rounded paper is confirmed by check A and a wrong coefficient is flagged", {
  s <- summary(stats::lm(mpg ~ wt + hp, mtcars))
  cf <- stats::coef(s)
  reported <- list(test = "lm", b = c(wt = two(cf[2, 1]), hp = two(cf[3, 1])),
                   se = c(wt = two(cf[2, 2]), hp = "0.01"), r2 = two(s$r.squared))
  ok <- do.call(check_reported, c(reported, lm_descriptives()))
  # Coefficients and R2 rest on the correlations: coherent at most.
  expect_equal(status_of(ok, "b:wt"), "coherent with the descriptives")
  expect_equal(status_of(ok, "r2"), "coherent with the descriptives")
  expect_equal(status_of(ok, "m:wt"), "coherent with the descriptives")
  expect_false(any(ok$numbers$status == "inconsistent"))
  bad <- do.call(check_reported, c(list(test = "lm", b = c(wt = "-3.50", hp = two(cf[3, 1]))),
                                   lm_descriptives()))
  expect_equal(status_of(bad, "b:wt"), "inconsistent")
})

test_that("a moderation without the product term's row stays unconfirmed, with a note", {
  fit <- summary(stats::lm(mpg ~ wt * hp, mtcars))
  cf <- stats::coef(fit)
  b <- stats::setNames(two(cf[, 1L]), c("(Intercept)", "wt", "hp", "wt:hp"))
  without <- do.call(check_reported, c(list(test = "lm_moderation", b = b, r2 = two(fit$r.squared)),
                                       lm_descriptives()))
  expect_true(all(c(status_of(without, "b:wt"), status_of(without, "b:hp"),
                    status_of(without, "b:wt:hp"), status_of(without, "r2")) == "unconfirmed"))
  expect_true(any(grepl("product term", without$notes)))

  d <- mtcars
  d$xz <- d$wt * d$hp
  nm <- c("wt", "hp", "wt:hp", "mpg (outcome)")
  r <- stats::cor(d[c("wt", "hp", "xz", "mpg")])
  dimnames(r) <- list(nm, nm)
  cols <- d[c("wt", "hp", "xz", "mpg")]
  full <- list(n = "32",
               m = stats::setNames(two(colMeans(cols)), nm),
               sd = stats::setNames(two(vapply(cols, stats::sd, numeric(1))), nm),
               r = fixed_matrix(r))
  with <- do.call(check_reported, c(list(test = "lm_moderation", b = b, r2 = two(fit$r.squared)),
                                    full))
  expect_equal(status_of(with, "b:wt:hp"), "coherent with the descriptives")
  expect_equal(status_of(with, "r2"), "coherent with the descriptives")
  expect_false(any(grepl("product term", with$notes)))
})

test_that("a correlation matrix and its lower triangle are read the same way", {
  desc <- lm_descriptives()
  lower <- desc$r[lower.tri(desc$r)]
  as_triangle <- desc
  as_triangle$r <- lower
  b <- c(wt = "-3.88", hp = "-0.03")
  full <- do.call(check_reported, c(list(test = "lm", b = b), desc))
  tri <- do.call(check_reported, c(list(test = "lm", b = b), as_triangle))
  expect_equal(full$numbers$status, tri$numbers$status)
})

test_that("a simple regression takes the descriptives of its predictor and outcome", {
  s <- summary(stats::lm(mpg ~ wt, mtcars))
  desc <- lm_descriptives("wt")
  res <- do.call(check_reported, c(list(test = "lm_simple", b = two(s$coefficients[2, 1]),
                                        r2 = two(s$r.squared)), desc))
  expect_equal(status_of(res, "b:wt"), "coherent with the descriptives")
  expect_equal(status_of(res, "r2"), "coherent with the descriptives")
})

test_that("mediation paths are confirmed from the three variables' descriptives", {
  d <- mtcars[c("wt", "hp", "mpg")]
  nm <- c("wt (X)", "hp (M)", "mpg (Y)")
  r <- stats::cor(d)
  dimnames(r) <- list(nm, nm)
  a <- stats::coef(summary(stats::lm(hp ~ wt, d)))
  res <- check_reported(test = "mediation", n = "32", b = c(a = two(a[2, 1])),
                        m = stats::setNames(two(colMeans(d)), nm),
                        sd = stats::setNames(two(vapply(d, stats::sd, numeric(1))), nm),
                        r = fixed_matrix(r))
  expect_equal(status_of(res, "b:a"), "coherent with the descriptives")
  wrong <- check_reported(test = "mediation", n = "32", b = c(a = "60.00"),
                          m = stats::setNames(two(colMeans(d)), nm),
                          sd = stats::setNames(two(vapply(d, stats::sd, numeric(1))), nm),
                          r = fixed_matrix(r))
  expect_equal(status_of(wrong, "b:a"), "inconsistent")
})

test_that("ranges are exact for one predictor and sound for three", {
  spec <- moment_spec("wt")
  spec$simple <- TRUE
  point <- function(x, digits) reported_interval(round(x, digits), digits, "=")
  iv <- list(n = reported_interval(32, NA, "="), `m:wt` = point(mean(mtcars$wt), 2),
             `sd:wt` = point(stats::sd(mtcars$wt), 2), `m:(response)` = point(mean(mtcars$mpg), 2),
             `sd:(response)` = point(stats::sd(mtcars$mpg), 2),
             r = point(stats::cor(mtcars$wt, mtcars$mpg), 2))
  rg <- moment_range(spec, "b", 1L, iv)
  truth <- unname(stats::coef(stats::lm(mpg ~ wt, mtcars))[2])
  expect_true(rg[["lower"]] <= truth && truth <= rg[["upper"]])
  # With unrounded inputs the exact range collapses to the value itself.
  exact <- lapply(names(iv), function(q) {
    if (q == "n") iv$n else list(lower = unname(iv[[q]]$point), upper = unname(iv[[q]]$point))
  })
  names(exact) <- names(iv)
  at_point <- moment_range(spec, "b", 1L, exact)
  expect_equal(at_point[["lower"]], at_point[["upper"]])
  fit <- moment_fit(32, c(3.22, 20.09), c(0.98, 6.03), matrix(c(1, -0.87, -0.87, 1), 2))
  expect_equal(at_point[["lower"]], fit$b)

  d <- mtcars[c("wt", "hp", "qsec", "mpg")]
  spec3 <- moment_spec(c("wt", "hp", "qsec"))
  iv3 <- list(n = reported_interval(32, NA, "="))
  for (v in names(d)) {
    q <- if (v == "mpg") "(response)" else v
    iv3[[paste0("m:", q)]] <- point(mean(d[[v]]), 2)
    iv3[[paste0("sd:", q)]] <- point(stats::sd(d[[v]]), 2)
  }
  r <- stats::cor(d)
  vars <- c("wt", "hp", "qsec", "(response)")
  for (i in 2:4) {
    for (j in seq_len(i - 1L)) iv3[[moment_pair(spec3, vars[j], vars[i])]] <- point(r[j, i], 2)
  }
  s <- stats::coef(summary(stats::lm(mpg ~ wt + hp + qsec, mtcars)))
  for (j in 1:3) {
    b <- moment_range(spec3, "b", j, iv3)
    expect_true(b[["lower"]] <= s[j + 1L, 1L] && s[j + 1L, 1L] <= b[["upper"]])
    se <- moment_range(spec3, "se", j, iv3)
    expect_true(se[["lower"]] <= s[j + 1L, 2L] && s[j + 1L, 2L] <= se[["upper"]])
  }
})

test_that("a box that cannot be bounded is not evaluable, not guessed", {
  spec <- moment_spec(c("a", "b", "c"))
  wide <- function(x) list(lower = x - 0.5, upper = x + 0.5)
  iv <- list(n = reported_interval(30, NA, "="))
  for (q in c(paste0("m:", c("a", "b", "c", "(response)")),
              paste0("sd:", c("a", "b", "c", "(response)")))) iv[[q]] <- wide(1)
  vars <- c("a", "b", "c", "(response)")
  for (i in 2:4) for (j in seq_len(i - 1L)) iv[[moment_pair(spec, vars[j], vars[i])]] <- wide(0.4)
  expect_true(all(is.na(moment_range(spec, "b", 1L, iv))))
})

test_that("unreadable descriptives abort with an input error", {
  desc <- lm_descriptives()
  b <- c(wt = "-3.88", hp = "-0.03")
  call_with <- function(...) do.call(check_reported, c(list(test = "lm", b = b), list(...)))
  expect_error(call_with(n = "32", m = unname(desc$m), sd = unname(desc$sd), r = desc$r),
               class = "reprokit_error_input")
  bad_names <- desc$r
  dimnames(bad_names) <- NULL
  expect_error(call_with(n = "32", m = desc$m, sd = desc$sd, r = bad_names),
               class = "reprokit_error_input")
  expect_error(call_with(n = "32", m = desc$m, sd = desc$sd, r = desc$r[-1L, -1L]),
               class = "reprokit_error_input")
  expect_error(call_with(n = "32", m = desc$m[-1L], sd = desc$sd, r = desc$r),
               class = "reprokit_error_input")
  asymmetric <- desc$r
  asymmetric[1L, 2L] <- ".10"
  expect_error(call_with(n = "32", m = desc$m, sd = desc$sd, r = asymmetric),
               class = "reprokit_error_input")
  expect_error(call_with(n = "32", m = desc$m, sd = desc$sd, r = desc$r[lower.tri(desc$r)][-1L]),
               class = "reprokit_error_input")
  expect_error(check_reported(test = "mediation", n = "32", m = c("1", "2"), sd = c("1", "2")),
               class = "reprokit_error_input")
  too_many <- lm_descriptives()
  expect_error(check_reported(test = "lm_simple", b = "-5.34", n = "32", m = too_many$m,
                              sd = too_many$sd, r = too_many$r),
               class = "reprokit_error_input")
})
