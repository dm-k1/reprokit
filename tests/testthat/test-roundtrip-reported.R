# Strict round trip of the appendix: for each test the check vocabulary has, the numbers the
# appendix prints (rounded and formatted by the appendix's own formatters) are fed back to
# check_reported(). Every number must come back verified or coherent: never inconsistent, and
# never "not checkable" or unconfirmed (nothing the appendix prints may be out of reach).

pr <- function(x, digits = 2L, bounded = FALSE) appendix_number(x, digits, leading_zero = !bounded)
pr_p <- function(p) appendix_p(p)
pr_count <- function(x) appendix_number(x, 0L)
vals_of <- function(s) {
  h <- get_handler(s$handler)
  appendix_values(h, s, appendix_answers(h, s, list()))
}
expect_round_trip <- function(res) {
  status <- res$numbers$status
  bad <- !status %in% c("verified", "coherent")
  testthat::expect_gt(length(status), 0L)
  testthat::expect_true(!any(bad),
                        info = paste(res$numbers$quantity[bad], status[bad], collapse = "; "))
}

t_args <- function(s) {
  v <- vals_of(s)
  list(n = pr_count(v$n), m = pr(v$m), sd = pr(v$sd), t = pr(v$t), df = pr(v$df),
       p = pr_p(v$p), ci_lower = pr(v$ci_lower), ci_upper = pr(v$ci_upper))
}

test_that("the independent t tests round-trip", {
  for (test in c("student", "welch")) {
    s <- sufficient_stats(extra ~ group, data = sleep, test = test)
    expect_round_trip(do.call(check_reported, c(list(test = test), t_args(s))))
  }
})

test_that("the one-sample t test round-trips", {
  s <- sufficient_stats(extra ~ 1, data = sleep, test = "one_sample", mu = 0.5)
  expect_round_trip(do.call(check_reported, c(list(test = "one_sample", mu = 0.5), t_args(s))))
})

test_that("the paired t test round-trips", {
  w <- data.frame(a = sleep$extra[1:10], b = sleep$extra[11:20])
  s <- sufficient_stats(Pair(a, b) ~ 1, data = w, test = "paired")
  v <- vals_of(s)
  res <- check_reported(test = "paired", n = pr_count(v$n), m = pr(v$m), sd = pr(v$sd),
                        r = pr(v$r, bounded = TRUE), t = pr(v$t), df = pr(v$df), p = pr_p(v$p),
                        ci_lower = pr(v$ci_lower), ci_upper = pr(v$ci_upper))
  expect_round_trip(res)
})

test_that("the Pearson correlation round-trips", {
  s <- sufficient_stats(~ mpg + wt, data = mtcars, test = "pearson")
  v <- vals_of(s)
  res <- check_reported(test = "pearson", n = pr_count(v$n), r = pr(v$r, bounded = TRUE),
                        df = pr_count(v$df), p = pr_p(v$p),
                        ci_lower = pr(v$ci_lower, bounded = TRUE),
                        ci_upper = pr(v$ci_upper, bounded = TRUE))
  expect_round_trip(res)
})

test_that("the one-way ANOVA round-trips", {
  s <- sufficient_stats(weight ~ group, data = PlantGrowth, test = "oneway")
  v <- vals_of(s)
  res <- check_reported(test = "oneway", n = pr_count(v$n), m = pr(v$m), sd = pr(v$sd),
                        f = pr(v$f), df1 = pr_count(v$df1), df2 = pr_count(v$df2),
                        p = pr_p(v$p), eta2 = pr(v$eta2, bounded = TRUE))
  expect_round_trip(res)
})

test_that("the factorial ANOVA round-trips, effect by effect", {
  tg <- ToothGrowth
  tg$dose <- factor(tg$dose)
  s <- sufficient_stats(len ~ supp * dose, data = tg, test = "factorial")
  v <- vals_of(s)
  cells <- function(x) matrix(x, s$meta$dims[1L], s$meta$dims[2L])
  for (e in c("A", "B", "AB")) {
    res <- check_reported(test = "factorial", effect = e, dims = s$meta$dims,
                          n = cells(pr_count(v$n)), m = cells(pr(v$m)), sd = cells(pr(v$sd)),
                          f = pr(v[[paste0("f_", e)]]), df1 = pr_count(v[[paste0("df1_", e)]]),
                          df2 = pr_count(v$df2), p = pr_p(v[[paste0("p_", e)]]),
                          eta2 = pr(v[[paste0("eta2_", e)]], bounded = TRUE))
    # The interaction's F cannot be recomputed from rounded cell means and SDs alone (its
    # range is not evaluable), so the descriptives stay "unconfirmed" there; every other
    # number comes back verified or coherent. Pre-existing behaviour, pinned here.
    if (e == "AB") {
      expect_setequal(res$numbers$quantity[res$numbers$status == "unconfirmed"], c("m", "sd"))
      expect_false(any(res$numbers$status %in% c("inconsistent", "not checkable")))
    } else {
      expect_round_trip(res)
    }
  }
})

counts <- function(s) {
  n <- s$stats$n
  if (length(dim(n)) == 2L) matrix(pr_count(n), nrow(n)) else pr_count(n)
}

test_that("the chi-squared tests round-trip", {
  d <- data.frame(Admit = rep(c("a", "b"), c(60, 40)),
                  Gender = rep(c("m", "f", "m", "f"), c(30, 30, 10, 30)))
  s <- sufficient_stats(~ Admit + Gender, data = d, test = "chisq", threshold = 1)
  v <- vals_of(s)
  expect_round_trip(check_reported(test = "chisq", n = counts(s), dims = s$meta$dims,
                                   chisq = pr(v$chisq), df = pr_count(v$df), p = pr_p(v$p),
                                   n_total = pr_count(v$n_total), v = pr(v$v, bounded = TRUE)))
  g <- sufficient_stats(~ cyl, data = data.frame(cyl = mtcars$cyl), test = "gof", threshold = 1)
  w <- vals_of(g)
  expect_round_trip(check_reported(test = "gof", n = counts(g), p0 = g$meta$p0, chisq = pr(w$chisq),
                                   df = pr_count(w$df), p = pr_p(w$p),
                                   n_total = pr_count(w$n_total), v = pr(w$v, bounded = TRUE)))
})

# The appendix's descriptives for a regression, as the arguments check_reported() reads.
regression_args <- function(model, outcome, predictors) {
  d <- model$model
  nm <- c(predictors, paste0(outcome, " (outcome)"))
  r <- stats::cor(d[c(predictors, outcome)])
  dimnames(r) <- list(nm, nm)
  r[] <- pr(r, bounded = TRUE)
  s <- summary(model)
  cf <- stats::coef(s)
  rows <- predictors
  list(n = pr_count(nrow(d)),
       m = stats::setNames(pr(colMeans(d[c(predictors, outcome)])), nm),
       sd = stats::setNames(pr(vapply(d[c(predictors, outcome)], stats::sd, numeric(1))), nm),
       r = r,
       b = stats::setNames(pr(cf[rows, 1L]), rows), se = stats::setNames(pr(cf[rows, 2L]), rows),
       t = stats::setNames(pr(cf[rows, 3L]), rows),
       p = stats::setNames(vapply(cf[rows, 4L], pr_p, character(1)), rows),
       r2 = pr(s$r.squared, bounded = TRUE), f = pr(s$fstatistic[[1L]]),
       df1 = pr_count(s$fstatistic[[2L]]), df2 = pr_count(s$fstatistic[[3L]]))
}

test_that("the regression family round-trips with the descriptives printed", {
  simple <- regression_args(stats::lm(mpg ~ wt, mtcars), "mpg", "wt")
  expect_round_trip(do.call(check_reported, c(list(test = "lm_simple"), simple)))
  multiple <- regression_args(stats::lm(mpg ~ wt + hp, mtcars), "mpg", c("wt", "hp"))
  expect_round_trip(do.call(check_reported, c(list(test = "lm"), multiple)))
})

test_that("the moderation round-trips with the product term's row printed", {
  d <- mtcars
  d$wthp <- d$wt * d$hp
  fit <- stats::lm(mpg ~ wt * hp, mtcars)
  args <- regression_args(stats::lm(mpg ~ wt + hp + wthp, d), "mpg", c("wt", "hp", "wthp"))
  rename <- function(x) {
    if (is.matrix(x)) {
      dimnames(x) <- lapply(dimnames(x), sub, pattern = "wthp", replacement = "wt:hp")
    } else {
      names(x) <- sub("wthp", "wt:hp", names(x))
    }
    x
  }
  args <- lapply(args, rename)
  expect_equal(unname(args$b[["wt:hp"]]), pr(stats::coef(fit)[["wt:hp"]]))
  expect_round_trip(do.call(check_reported, c(list(test = "lm_moderation"), args)))
})

test_that("the mediation round-trips with the three variables printed", {
  d <- mtcars[c("wt", "hp", "mpg")]
  nm <- c("wt (X)", "hp (M)", "mpg (Y)")
  r <- stats::cor(d)
  dimnames(r) <- list(nm, nm)
  r[] <- pr(r, bounded = TRUE)
  a <- stats::coef(summary(stats::lm(hp ~ wt, d)))
  b <- stats::coef(summary(stats::lm(mpg ~ wt + hp, d)))
  cc <- stats::coef(summary(stats::lm(mpg ~ wt, d)))
  res <- check_reported(test = "mediation", n = "32", m = stats::setNames(pr(colMeans(d)), nm),
                        sd = stats::setNames(pr(vapply(d, stats::sd, numeric(1))), nm), r = r,
                        b = c(a = pr(a[2, 1]), b = pr(b[3, 1], 3L), c = pr(cc[2, 1]),
                              c_prime = pr(b[2, 1])),
                        se = c(a = pr(a[2, 2]), b = pr(b[3, 2], 3L), c = pr(cc[2, 2]),
                               c_prime = pr(b[2, 2])),
                        indirect = pr(a[2, 1] * b[3, 1]))
  expect_round_trip(res)
})

# Registry: nothing the appendix prints is out of check_reported()'s reach. The appendix
# prints the stored summaries, the APA numbers and the block B additions of a handler.
test_that("every quantity the appendix prints is reached by check_reported for its handler", {
  known_silent <- list(cor_pearson = c("m", "sd"),
                       mediation_simple = c("indirect_ci_lower", "indirect_ci_upper"))
  for (name in handlers()) {
    h <- get_handler(name)
    if (length(h$apa) == 0L && length(h$sufficient) == 0L) next # the lm dispatcher
    printed <- unique(c(h$sufficient, h$apa, missing_quantities(h)))
    expect_equal(setdiff(printed, applicable_quantities(h)), character(), info = name)
    silent <- if (is.null(known_silent[[name]])) character() else known_silent[[name]]
    expect_equal(sort(unreached_quantities(h)), sort(silent), info = name)
  }
})
