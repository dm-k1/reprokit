product <- function() {
  relation("product", c("n", "r"), "t", function(vals, variant) vals$n * vals$r)
}

test_that("relation_range evaluates every corner of a known box", {
  box <- list(n = list(lower = 2, upper = 3), r = list(lower = -1, upper = 4))
  expect_equal(relation_range(product(), box), c(lower = -3, upper = 12))
})

test_that("exact inputs add no dimension and vector quantities add one per value", {
  diff_rel <- relation("diff", "m", "t", function(vals, variant) vals$m[1] - vals$m[2])
  box <- list(m = list(lower = c(1, 2), upper = c(1.5, 2.5)))
  expect_equal(relation_range(diff_rel, box), c(lower = -1.5, upper = -0.5))
  expect_equal(relation_range(product(), list(n = list(lower = 5, upper = 5),
                                              r = list(lower = 1, upper = 2))),
               c(lower = 5, upper = 10))
})

test_that("more than 2^14 corners is refused", {
  wide <- relation("wide", "m", "t", function(vals, variant) sum(vals$m))
  box <- list(m = list(lower = rep(0, 15), upper = rep(1, 15)))
  expect_error(relation_range(wide, box), "2\\^14")
})

test_that("a missing input is refused", {
  expect_error(relation_range(product(), list(n = list(lower = 1, upper = 1))), "needs r")
})

test_that("stationary points of a non-monotone relation extend the corner range", {
  square <- relation("square", "r", "t", function(vals, variant) vals$r^2,
                     stationary = function(intervals) list(list(r = 0)))
  box <- list(r = list(lower = -1, upper = 2))
  expect_equal(relation_range(square, box), c(lower = 0, upper = 4))
  without <- square
  without$stationary <- NULL
  expect_equal(relation_range(without, box), c(lower = 1, upper = 4))
})

test_that("relation() rejects unknown quantity names", {
  expect_error(relation("bad", "x", "t", function(vals, variant) 1), "Unknown quantity")
})

# Boxes of reported numbers, one entry per handler: values as a paper would
# print them. The second t_paired box is built so the corners alone fail: sd[1]
# can sit at r * sd[2] inside its interval (t peaks there), and the interval of
# t straddles 0 (the two-sided p of 1 lies inside it).
sample_boxes <- list(
  list(handler = "t_paired",
       paper = list(n = "20", m = c("5.10", "4.20"), sd = c("1.80", "2.00"), r = "0.500",
                    t = "2.85", df = "19")),
  list(handler = "t_paired",
       paper = list(n = "20", m = c("5.0", "4.0"), sd = c("2.0", "2.0"), r = "0.99",
                    t = "0.0", df = "19")),
  list(handler = "cor_pearson",
       paper = list(n = "32", r = "0.400", t = "2.50", df = "30")),
  # Small n, r near +-1 and sd near 0, where a rounding box meets the edge of a
  # function's domain (the boxes are clamped, as check_reported() does).
  list(handler = "cor_pearson",
       paper = list(n = "4", r = "0.99", t = "7.00", df = "2")),
  list(handler = "cor_pearson",
       paper = list(n = "5", r = "-0.999", t = "-39.0", df = "3")),
  list(handler = "cor_pearson", paper = list(n = "32", r2 = "0.160")),
  list(handler = "cor_pearson", paper = list(n = "4", r2 = "0.01")),
  list(handler = "anova_oneway", paper = list(f = "5.40", df1 = "2", df2 = "27", eta2 = "0.29")),
  list(handler = "t_independent", paper = list(t = "2.10", df = "30", n = c("16", "16"))),
  list(handler = "t_paired",
       paper = list(n = "3", m = c("5.0", "4.0"), sd = c("0.01", "0.02"), r = "0.90",
                    t = "5.0", df = "2")),
  list(handler = "t_paired",
       paper = list(n = "10", m = c("5", "4"), sd = c("0.00", "2.00"), r = "-0.99",
                    t = "1.0", df = "9"))
)

box_of <- function(paper) {
  Map(function(x, quantity) {
    restrict_to_domain(interval_bounds(reported_value(x)), quantity, x)
  }, paper, names(paper))
}

# Output of `rel` at `draws` uniform random points of the box.
sampled_outputs <- function(rel, box, variant, draws) {
  points <- lapply(seq_len(draws), function(i) {
    lapply(box[rel$inputs], function(b) {
      b$lower + stats::runif(length(b$lower)) * (b$upper - b$lower)
    })
  })
  vapply(points, function(point) rel$fn(point, variant), numeric(1))
}

expect_range_contains <- function(range, sampled, info) {
  slack <- 1e-9 * max(1, abs(range))
  testthat::expect_gte(min(sampled), range[["lower"]] - slack, label = paste(info, "sampled min"))
  testthat::expect_lte(max(sampled), range[["upper"]] + slack, label = paste(info, "sampled max"))
}

expect_samples_contained <- function(draws) {
  for (spec in sample_boxes) {
    box <- box_of(spec$paper)
    for (rel in get_handler(spec$handler)$relations) {
      if (!all(rel$inputs %in% names(box))) next # relations on quantities the paper omits
      for (variant in variant_combinations(rel$variants)) {
        range <- relation_range(rel, box, variant)
        sampled <- sampled_outputs(rel, box, variant, draws)
        # Where the relation is not finite the range is not evaluable and
        # check_reported() skips it; the containment claim is for finite ranges.
        if (!all(is.finite(range))) next
        expect_range_contains(range, sampled[is.finite(sampled)],
                              paste(spec$handler, rel$name, paste(variant, collapse = "+")))
      }
    }
  }
}

test_that("relation_range contains a random sample for every registered relation", {
  set.seed(1)
  expect_samples_contained(300L)
})

test_that("relation_range contains a dense random sample for every registered relation", {
  skip_on_cran() # exhaustive: about 80 s
  set.seed(1)
  expect_samples_contained(20000L)
})

test_that("t_from_descriptives has an interior maximum that the corners miss", {
  rel <- get_handler("t_paired")$relations[[2L]]
  expect_equal(rel$name, "t_from_descriptives")
  # Only sd[1] is uncertain, so a dense scan over it is the true range. r * sd[2]
  # = 1.98 lies inside [1.95, 2.05].
  box <- list(n = list(lower = 20, upper = 20),
              m = list(lower = c(5, 4), upper = c(5, 4)),
              sd = list(lower = c(1.95, 2), upper = c(2.05, 2)),
              r = list(lower = 0.99, upper = 0.99))
  scan <- vapply(seq(1.95, 2.05, length.out = 100001L), function(sd1) {
    rel$fn(list(n = 20, m = c(5, 4), sd = c(sd1, 2), r = 0.99), NULL)
  }, numeric(1))
  corners_only <- rel
  corners_only$stationary <- NULL
  corner_range <- relation_range(corners_only, box)
  full_range <- relation_range(rel, box)
  expect_lt(corner_range[["upper"]], max(scan) - 0.05)
  expect_equal(full_range[["upper"]], max(scan), tolerance = 1e-8)
  expect_equal(full_range[["lower"]], min(scan), tolerance = 1e-12)
})

test_that("two-sided p reaches 1 when the interval of t straddles 0", {
  rel <- get_handler("t_paired")$relations[[3L]]
  expect_equal(rel$name, "p_from_t")
  box <- list(t = interval_bounds(reported_value("0.00")),
              df = list(lower = 19, upper = 19))
  corners_only <- rel
  corners_only$stationary <- NULL
  corner_range <- relation_range(corners_only, box, "two.sided")
  full_range <- relation_range(rel, box, "two.sided")
  expect_lt(corner_range[["upper"]], 0.997)
  expect_equal(full_range[["upper"]], 1)
  shifted <- list(t = interval_bounds(reported_value("0.50")), df = box$df)
  expect_equal(relation_range(rel, shifted, "two.sided"),
               relation_range(corners_only, shifted, "two.sided"))
})

ci_relation <- function(name, handler = "t_independent") {
  Filter(function(r) r$name == name, get_handler(handler)$relations)[[1L]]
}
two_sd_box <- function(n, lower, upper) {
  list(n = list(lower = n, upper = n), m = list(lower = c(5, 4.2), upper = c(5, 4.2)),
       sd = list(lower = lower, upper = upper))
}

test_that("the Student CI range is the corners of the SD box, nothing searched", {
  rel <- ci_relation("ci_lower_from_descriptives")
  box <- two_sd_box(c(8, 12), c(1.5, 2.5), c(2.5, 4.5))
  variant <- c(test = "student", level = "0.95")
  corners_only <- rel
  corners_only$range <- NULL
  corners_only$stationary <- NULL
  expect_equal(relation_range(rel, box, variant), relation_range(corners_only, box, variant))
})

test_that("a Welch box that holds the half-width minimum gets a lower end below it", {
  # Small groups: the t quantile falls as the SDs (and so the df) rise while the standard error
  # rises too, so the half-width is smallest inside the box; the corners miss that.
  rel <- ci_relation("ci_upper_from_descriptives")
  box <- two_sd_box(c(2, 5), c(1, 1), c(4, 4))
  variant <- c(test = "welch", level = "0.95")
  corners_only <- rel
  corners_only$range <- NULL
  corners_only$stationary <- NULL
  corner <- relation_range(corners_only, box, variant)
  grid <- seq(1, 4, length.out = 61)
  fine <- min(outer(grid, grid, Vectorize(function(a, b) {
    rel$fn(list(n = c(2, 5), m = c(5, 4.2), sd = c(a, b)), variant)
  })))
  closed <- relation_range(rel, box, variant)
  expect_lt(fine, corner[["lower"]] - 0.1)
  expect_lte(closed[["lower"]], fine)
  # The largest half-width is at a corner, so the other end is exact.
  expect_equal(closed[["upper"]], corner[["upper"]])
})

test_that("implied r from the paired t and CI holds every r that fits the report", {
  n <- 30
  se <- sqrt(1.8^2 + 2^2 - 2 * 0.6 * 1.8 * 2) / sqrt(n)
  q <- stats::qt(0.975, n - 1)
  d <- 0.8
  fmt2 <- function(x) formatC(x, format = "f", digits = 2)
  report <- list(n = list(lower = n, upper = n),
                 m = interval_bounds(reported_value(c("5.10", "4.30"))),
                 sd = interval_bounds(reported_value(c("1.80", "2.00"))),
                 t = interval_bounds(reported_value(fmt2(d / se))),
                 ci_lower = interval_bounds(reported_value(fmt2(d - q * se))))
  r_grid <- seq(-0.999, 0.999, length.out = 401)
  for (name in c("t_from_descriptives", "ci_lower_from_descriptives")) {
    rel <- ci_relation(name, "t_paired")
    variant <- if (is.null(rel$variants)) NULL else "0.95"
    found <- solve_for(rel, report[setdiff(names(report), c("t", "ci_lower"))], "r",
                       report[[rel$output]], c(-1, 1), variant)
    expect_true(found$feasible)
    expect_gte(0.6, found$lower)
    expect_lte(0.6, found$upper)
    target <- report[[rel$output]]
    fits <- vapply(r_grid, function(r) {
      at <- c(report[c("n", "m", "sd")], list(r = list(lower = r, upper = r)))
      out <- relation_range(rel, at, variant)
      intervals_overlap(out[["lower"]], out[["upper"]], target$lower, target$upper)
    }, logical(1))
    expect_true(any(fits))
    expect_gte(min(r_grid[fits]), found$lower)
    expect_lte(max(r_grid[fits]), found$upper)
  }
})

test_that("implied r from the correlation CI and t inverts tanh and the t formula", {
  n <- 40
  r <- 0.45
  fmt2 <- function(x) formatC(x, format = "f", digits = 2)
  z <- stats::qnorm(0.975) / sqrt(n - 3)
  lower <- tanh(atanh(r) - z)
  upper <- tanh(atanh(r) + z)
  n_box <- list(n = list(lower = n, upper = n))
  rel_lower <- ci_relation("ci_lower_from_r", "cor_pearson")
  found <- solve_for(rel_lower, n_box, "r", reported_value(fmt2(lower)),
                     c(-1, 1), "0.95")
  expect_lt(abs(found$lower - r), 0.01)
  expect_lt(abs(found$upper - r), 0.01)
  rel_upper <- ci_relation("ci_upper_from_r", "cor_pearson")
  found <- solve_for(rel_upper, n_box, "r", reported_value(fmt2(upper)),
                     c(-1, 1), "0.95")
  expect_lt(abs(found$lower - r), 0.01)
  rel_t <- ci_relation("t_from_r", "cor_pearson")
  t <- r * sqrt(n - 2) / sqrt(1 - r^2)
  found <- solve_for(rel_t, n_box, "r", list(lower = t, upper = t), c(-1, 1))
  expect_equal(c(found$lower, found$upper), c(r, r), tolerance = 1e-6)
})

test_that("solve_for reports infeasible when no value reaches the reported output", {
  rel <- ci_relation("t_from_descriptives", "t_paired")
  intervals <- list(n = list(lower = 30, upper = 30),
                    m = interval_bounds(reported_value(c("5.10", "5.09"))),
                    sd = interval_bounds(reported_value(c("1.80", "2.00"))))
  found <- solve_for(rel, intervals, "r", reported_value("50.00"), c(-1, 1))
  expect_false(found$feasible)
  expect_true(is.na(found$lower))
})

test_that("a case the inversion cannot prove gives no implied r, never an error", {
  # An SD interval that reaches 0: the SD of the differences no longer depends on r.
  rel <- ci_relation("t_from_descriptives", "t_paired")
  intervals <- list(n = list(lower = 30, upper = 30),
                    m = interval_bounds(reported_value(c("5.10", "4.30"))),
                    sd = list(lower = c(0, 1.5), upper = c(0.5, 2.5)))
  expect_null(solve_for(rel, intervals, "r", reported_value("2.10"), c(-1, 1)))
  # A relation with no inversion for the missing input.
  plain <- relation("plain", c("n", "r"), "t", function(vals, variant) vals$n * vals$r)
  expect_null(solve_for(plain, list(n = list(lower = 1, upper = 1)), "r",
                        list(lower = 0, upper = 1), c(-1, 1)))
})

test_that("register_handler validates the new fields", {
  expect_error(register_handler("bad", "f", "a", "summaries_insufficient", "n", lost = "x",
                                matches = function(x, ...) FALSE,
                                design = apa_design("tstat", "d")),
               "Unknown quantity name in `design`")
  expect_error(register_handler("bad", "f", "a", "summaries_insufficient", "n", lost = "x",
                                matches = function(x, ...) FALSE, apa = c("n", "t")),
               "unused argument")
  expect_error(register_handler("bad", "f", "a", "summaries_insufficient", "n", lost = "x",
                                matches = function(x, ...) FALSE, relations = list(1)))
})

test_that("the t CI range has plain lower and upper names even for named means", {
  rel <- Filter(function(r) r$name == "ci_lower_from_descriptives",
                get_handler("t_independent")$relations)[[1L]]
  box <- list(n = list(lower = c(10, 10), upper = c(10, 10)),
              m = list(lower = c(`1` = 0.75, `2` = 2.33), upper = c(`1` = 0.75, `2` = 2.33)),
              sd = list(lower = c(1.79, 2), upper = c(1.79, 2)))
  out <- relation_range(rel, box, c(test = "welch", level = "0.95"))
  expect_named(out, c("lower", "upper"))
})
