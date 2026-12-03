# Extracted from test-two-checks.R:128

# prequel ----------------------------------------------------------------------
sleep_groups <- function() {
  d <- datasets::sleep
  list(x = d$extra[d$group == 1], y = d$extra[d$group == 2])
}
paper_welch <- function(...) {
  g <- sleep_groups()
  result <- stats::t.test(g$x, g$y)
  paper <- list(n = c("10", "10"), m = fixed(c(mean(g$x), mean(g$y)), 2),
                sd = fixed(c(sd(g$x), sd(g$y)), 2), t = fixed(result$statistic, 2),
                df = fixed(result$parameter, 2), p = fixed(result$p.value, 3))
  replace <- list(...)
  paper[names(replace)] <- replace
  paper
}
check_welch <- function(...) do.call(check_reported, c(list(test = "welch"), paper_welch(...)))
number_row <- function(checked, quantity) {
  checked$numbers[checked$numbers$quantity == quantity, , drop = FALSE]
}

# test -------------------------------------------------------------------------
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
      m = fixed(tapply(datasets::PlantGrowth$weight, datasets::PlantGrowth$group, mean), 2),
      sd = fixed(tapply(datasets::PlantGrowth$weight, datasets::PlantGrowth$group, sd), 2),
      f = fixed(oneway[["F value"]][1L], 2), df1 = "2", df2 = "27",
      p = fixed(oneway[["Pr(>F)"]][1L], 3)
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
    # A results row has at least one input that is not a descriptive.
    results <- rows$layer == "results"
    expect_true(all(lengths(non_descriptive[results]) > 0L), info = case)
    # A descriptives row never takes a reported result as an input: whatever is not a
    # descriptive there is a number another descriptives row derived.
    derived <- rows$output[!results]
    for (i in which(!results)) {
      expect_true(all(non_descriptive[[i]] %in% derived), info = case)
    }
  }
