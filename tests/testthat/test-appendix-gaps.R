# What the appendix prints but check_reported() cannot check (ADR 0039, point 7).
#
# A printed quantity is checkable when some relation uses it. The ones no relation uses are
# either not checkable by nature (the handler declares why) or work still to do (empty).

test_that("every printed quantity nothing checks is declared not checkable, with a reason", {
  for (name in reprokit::handlers()) {
    # A handler without a design (the family dispatcher) prints no appendix of its own.
    if (is.null(reprokit:::get_handler(name)$design)) next
    reasons <- unchecked_by_nature(name)
    declared <- c(as.character(names(reasons)), work_to_do[[name]])
    expect_setequal(printed_but_unchecked(name), declared)
    expect_true(all(nzchar(reasons)), info = name)
  }
  expect_length(unlist(work_to_do), 0L)
  # By nature: Pearson's means and SDs, and the bootstrap interval of the indirect effect.
  expect_setequal(names(unchecked_by_nature("cor_pearson")), c("m", "sd"))
  expect_setequal(names(unchecked_by_nature("mediation_simple")),
                  c("indirect_ci_lower", "indirect_ci_upper"))
})

test_that("the printed matrices are covered element by element by the relations", {
  fits <- list(
    lm_multiple = function() sufficient_stats(stats::lm(mpg ~ wt + hp + qsec, data = mtcars)),
    lm_moderation = function() sufficient_stats(stats::lm(mpg ~ wt * hp, data = mtcars)),
    mediation_simple = function() {
      sufficient_stats(mpg ~ wt, data = mtcars, test = "mediation", mediator = "hp")
    }
  )
  for (name in names(fits)) {
    h <- reprokit:::get_handler(name)
    table <- if (name == "mediation_simple") {
      reprokit:::mediation_table_text(fits[[name]](), 2L)
    } else {
      reprokit:::lm_table_text(fits[[name]](), 2L)
    }
    # The quantities the relations take for these variables, one per printed matrix element:
    # every correlation of the printed lower triangle, each exactly once.
    p <- length(table$vars)
    outcome <- if (name == "mediation_simple") table$vars[p] else "(response)"
    spec <- reprokit:::moment_spec(setdiff(table$vars, outcome), outcome)
    taken <- reprokit:::moment_inputs(spec)
    expect_equal(sum(startsWith(taken, "r:")), p * (p - 1L) / 2L, info = name)
    expect_false(anyDuplicated(taken) > 0L, info = name)
    expect_true("r_all" %in% reprokit:::matrix_quantities(taken), info = name)
    expect_true("r_all" %in% reprokit:::relation_quantities(h), info = name)
  }
  # Moderation: xz is the product term's mean, SD and correlation with each other variable.
  h <- reprokit:::get_handler("lm_moderation")
  named <- reprokit:::names_used(h)
  expect_true(all(c("m:x:z", "sd:x:z", "r:x|x:z", "r:z|x:z", "r:x:z|(response)") %in% named))
  expect_true("xz" %in% reprokit:::relation_quantities(h))
  # Partial use does not count: a matrix missing one element is not covered.
  expect_false("xz" %in% reprokit:::matrix_quantities(setdiff(named, "r:x|x:z")))
  expect_false("r_all" %in% reprokit:::matrix_quantities(setdiff(named, "r:x|x:z")))
  # No matrix is conjured for a test without one.
  expect_false(any(c("r_all", "xz") %in%
                     reprokit:::relation_quantities(reprokit:::get_handler("cor_pearson"))))
})
