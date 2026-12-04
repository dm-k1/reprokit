# Two checks per reported number: from the descriptives, and against the other results.

printed <- function(x, digits) formatC(unname(x), format = "f", digits = digits)

sleep_groups <- function() {
  d <- datasets::sleep
  list(x = d$extra[d$group == 1], y = d$extra[d$group == 2])
}

# The numbers a paper reports for the Welch test on the sleep data (n, M, SD, t, df, p).
paper_welch <- function(...) {
  g <- sleep_groups()
  result <- stats::t.test(g$x, g$y)
  paper <- list(n = c("10", "10"), m = printed(c(mean(g$x), mean(g$y)), 2),
                sd = printed(c(sd(g$x), sd(g$y)), 2), t = printed(result$statistic, 2),
                df = printed(result$parameter, 2), p = printed(result$p.value, 3))
  replace <- list(...)
  paper[names(replace)] <- replace
  paper
}

check_welch <- function(...) do.call(check_reported, c(list(test = "welch"), paper_welch(...)))

number_row <- function(checked, quantity) {
  checked$numbers[checked$numbers$quantity == quantity, , drop = FALSE]
}

test_that("a Welch report with n, M, SD, t, df and p verifies t, df and p", {
  checked <- check_welch()
  expect_true(checked$consistent)
  for (quantity in c("t", "df", "p")) {
    expect_equal(status_of(checked, quantity), "verified", info = quantity)
    row <- number_row(checked, quantity)
    expect_equal(row$descriptives, "holds", info = quantity)
    expect_equal(row$results, "holds", info = quantity)
  }
  p <- number_row(checked, "p")
  # p is recomputed from the t and df the descriptives give, not from the reported ones.
  expect_match(p$descriptives_against, "p_from_t (via ", fixed = TRUE)
  expect_match(p$descriptives_against, "t_from_descriptives", fixed = TRUE)
  expect_equal(p$results_against, "p_from_t")
  expect_match(p$descriptives_range, " to ")
  # The descriptives are inputs of the chain: coherent, not verified (nothing recomputes them).
  expect_equal(status_of(checked, "n"), "coherent with the results")
})

test_that("p that fits the reported t and df but not the descriptives is inconsistent", {
  # t = -2.50 and df = 17.78 give p = .022, and that is what is reported; the descriptives
  # give t = -1.86 and p = .079.
  checked <- check_welch(t = "-2.50", df = "17.78", p = "0.022")
  expect_false(checked$consistent)
  p <- number_row(checked, "p")
  expect_equal(p$status, "inconsistent")
  expect_equal(p$descriptives, "fails")
  expect_equal(p$results, "holds")
  expect_match(p$descriptives_range, "^0\\.07[0-9]+ to 0\\.08[0-9]+$")
  expect_true(is.na(p$results_range) || nzchar(p$results_range))
  expect_equal(number_row(checked, "t")$descriptives, "fails")
  expect_equal(number_row(checked, "t")$results, "holds")
})

test_that("t that fits the descriptives but p that does not fit t fails the results check", {
  checked <- check_welch(p = "0.500")
  expect_false(checked$consistent)
  expect_equal(number_row(checked, "t")$descriptives, "holds")
  p <- number_row(checked, "p")
  expect_equal(p$results, "fails")
  expect_match(p$results_range, " to ")
  expect_equal(p$status, "inconsistent")
  expect_equal(number_row(checked, "t")$status, "inconsistent")
})

test_that("a Student-only df and a Welch-only t cannot both fit: inconsistent", {
  # Unequal n and SD: the Welch t is 1.60 (Student: 2.28) and the Welch df is 5.48 (Student: 18).
  args <- list(n = c("6", "14"), m = c("5.00", "3.00"), sd = c("3.00", "1.00"))
  mixed <- do.call(check_independent, c(args, list(t = "1.60", df = "18")))
  expect_false(mixed$consistent)
  for (quantity in c("t", "df")) {
    expect_equal(status_of(mixed, quantity), "inconsistent", info = quantity)
    expect_equal(number_row(mixed, quantity)$descriptives, "fails", info = quantity)
  }
  # Each number fits one version alone: the failure is the joint choice.
  fitting <- mixed$relations[mixed$relations$checked & mixed$relations$layer == "descriptives", ]
  expect_true(all(tapply(fitting$fits, fitting$relation, any)))
  expect_false(any(tapply(fitting$fits, fitting$test, all)))
  # Either version alone is consistent.
  welch <- do.call(check_independent, c(args, list(t = "1.60", df = "5.48")))
  student <- do.call(check_independent, c(args, list(t = "2.28", df = "18")))
  expect_true(welch$consistent)
  expect_true(student$consistent)
  expect_equal(status_of(welch, "df"), "verified")
  expect_equal(status_of(student, "t"), "verified")
})

test_that("the layer of every relation follows from its inputs, with none repeated", {
  paired <- paper_paired()
  paired$true_r <- NULL
  oneway <- summary(stats::aov(weight ~ group, datasets::PlantGrowth))[[1L]]
  cases <- list(
    welch = check_welch(),
    welch_wrong_p = check_welch(p = "0.500"),
    both_versions = do.call(check_independent, paper_welch()),
    paired = do.call(check_reported, c(list(test = "paired"), paired)),
    pearson = do.call(check_reported, c(list(test = "pearson"), paper_pearson())),
    pearson_df_only = check_pearson(r = ".41", df = "28", p = ".024"),
    oneway = check_reported(
      "oneway", n = c("10", "10", "10"),
      m = printed(tapply(datasets::PlantGrowth$weight, datasets::PlantGrowth$group, mean), 2),
      sd = printed(tapply(datasets::PlantGrowth$weight, datasets::PlantGrowth$group, sd), 2),
      f = printed(oneway[["F value"]][1L], 2), df1 = "2", df2 = "27",
      p = printed(oneway[["Pr(>F)"]][1L], 3)
    ),
    factorial = {
      d <- factorial_unbalanced()
      paper <- paper_factorial(d, "A")
      do.call(check_factorial, paper[setdiff(names(paper), c("dims"))])
    }
  )
  key_columns <- c("relation", "layer", "variant", relation_variant_kinds())
  for (case in names(cases)) {
    rows <- cases[[case]]$relations
    expect_true(nrow(rows) > 0L, info = case)
    expect_true(all(rows$layer %in% c("descriptives", "results")), info = case)
    # No relation is repeated within a layer: each variant (and joint choice) once.
    expect_false(anyDuplicated(rows[, key_columns]) > 0L, info = case)
    inputs <- strsplit(rows$inputs, ", ", fixed = TRUE)
    non_descriptive <- lapply(inputs, function(x) x[!is_descriptive(x)])
    # A results row has at least one input that is not a descriptive, or a count implied by a
    # reported result (n from df).
    results <- rows$layer == "results"
    implied <- names(cases[[case]]$implied_inputs)
    tainted <- lapply(inputs, function(x) union(x[!is_descriptive(x)], intersect(x, implied)))
    expect_true(all(lengths(tainted[results]) > 0L), info = case)
    # A descriptives row never takes a reported result as an input: whatever is not a
    # descriptive there is a number another descriptives row derived.
    derived <- rows$output[!results]
    for (i in which(!results)) {
      expect_true(all(non_descriptive[[i]] %in% derived), info = case)
    }
  }
})
