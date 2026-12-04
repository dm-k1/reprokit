# Round-trip tests: real analyses, numbers rounded as a paper would, then checked.

test_that("a complete paired t-test report is consistent at level 3", {
  checked <- run_check("paired", paper_paired())
  expect_s3_class(checked, "reprokit_check")
  expect_true(checked$consistent)
  expect_equal(checked$level, 3L)
  expect_false(any(checked$numbers$status %in% c("inconsistent", "not checkable")))
  # Everything that rests on the correlation between the conditions is coherent with the
  # descriptives at most; only df, which follows from n, is verified.
  for (quantity in c("t", "p", "ci_lower", "ci_upper")) {
    expect_equal(status_of(checked, quantity), "coherent with the descriptives", info = quantity)
  }
  expect_equal(status_of(checked, "df"), "verified")
  # An input to a holding relation that goes through the correlation is coherent with the
  # descriptives too; only an output recomputed from per-variable summaries is verified.
  expect_equal(status_of(checked, "n"), "coherent with the descriptives")
  expect_equal(status_of(checked, "r"), "coherent with the descriptives")
  expect_equal(checked$ceiling, paste0("Highest level from summaries: coherent with the ",
                                       "descriptives. Verifying needs the raw data."))
})

test_that("without r the paired report is level 1 and implies a range for r", {
  paper <- paper_paired()
  checked <- run_check("paired", paper, drop = c("r", "ci_lower", "ci_upper"))
  expect_true(checked$consistent)
  expect_equal(checked$level, 1L)
  expect_equal(status_of(checked, "m"), "unconfirmed")
  expect_equal(status_of(checked, "sd"), "unconfirmed")
  expect_equal(checked$numbers$checked_against[checked$numbers$quantity == "m"],
               "t_from_descriptives (needs r)")
  expect_equal(status_of(checked, "t"), "coherent with the results")
  # Reporting r would take t one step up, never to "verified".
  expect_match(checked$numbers$checked_against[checked$numbers$quantity == "t"],
               "would make it coherent with the descriptives (needs r)", fixed = TRUE)
  expect_equal(checked$missing$quantity, "r")
  expect_equal(checked$missing$would_reach_level, 3L)
  implied <- checked$implied$r
  expect_true(implied$feasible)
  expect_gte(paper$true_r, implied$lower - implied$resolution)
  expect_lte(paper$true_r, implied$upper + implied$resolution)
})

test_that("the CI adds a second constraint on r", {
  paper <- paper_paired()
  with_ci <- run_check("paired", paper, drop = "r")
  without_ci <- run_check("paired", paper, drop = c("r", "ci_lower", "ci_upper"))
  expect_lte(with_ci$implied$r$upper - with_ci$implied$r$lower,
             without_ci$implied$r$upper - without_ci$implied$r$lower + 1e-12)
  expect_gte(paper$true_r, with_ci$implied$r$lower - with_ci$implied$r$resolution)
})

test_that("a planted error in t is flagged as inconsistent", {
  paper <- paper_paired()
  genuine_t <- paper$t
  paper$t <- sub("4.06", "4.66", paper$t, fixed = TRUE)
  expect_false(identical(paper$t, genuine_t))
  checked <- run_check("paired", paper)
  expect_false(checked$consistent)
  expect_equal(status_of(checked, "t"), "inconsistent")
  expect_output(print(checked), "inconsistent with the reported statistics")
})

test_that("a planted error in p is flagged with only t, df and p", {
  checked <- check_reported(test = "paired", t = "-4.06", df = "9", p = ".030")
  expect_false(checked$consistent)
  expect_true(all(checked$numbers$status == "inconsistent"))
})

test_that("a complete Pearson report is consistent at level 3 with nothing unchecked", {
  checked <- run_check("pearson", paper_pearson())
  expect_true(checked$consistent)
  expect_equal(checked$level, 3L)
  expect_true(all(checked$numbers$status == "coherent with the results"))
  expect_equal(nrow(checked$missing), 0L)
})

test_that("a planted error in a Pearson CI bound is flagged", {
  paper <- paper_pearson()
  paper$ci_upper <- "-0.644"
  checked <- run_check("pearson", paper)
  expect_false(checked$consistent)
  expect_equal(status_of(checked, "ci_upper"), "inconsistent")
})

test_that("variants report which tail fits", {
  # One-tailed p for t = -4.06, df = 9 is .0014; two-sided is .0028.
  checked <- check_paired(t = "-4.06", df = "9", p = ".001")
  fits <- stats::setNames(checked$variants$tail$fits, checked$variants$tail$variant)
  expect_true(fits[["less"]])
  expect_false(fits[["two.sided"]])
  expect_false(fits[["greater"]])
  only_less <- check_paired(t = "-4.06", df = "9", p = ".001", variants = "less")
  expect_equal(only_less$variants$tail$variant, "less")
  expect_true(only_less$consistent)
  expect_error(check_paired(t = "-4.06", df = "9", p = ".001", variants = "both"),
               "Unknown variant")
})

test_that("nothing checkable gives level 0 and says so", {
  checked <- check_paired(m = c("5.10", "4.20"))
  expect_equal(checked$level, 0L)
  expect_output(print(checked), "No check was possible")
})

test_that("print gives the verdict and the level, with no caveat when consistent", {
  out <- paste(utils::capture.output(print(run_check("paired", paper_paired()))),
               collapse = "\n")
  expect_match(out, "consistent with the reported statistics")
  expect_match(out, "Level 3")
  expect_false(grepl("cannot all be correct as reported", out))
  expect_false(grepl("error", out, ignore.case = TRUE))
})

test_that("input errors are clear", {
  expect_error(check_reported(test = "paired", "2.85"), "named by its quantity")
  expect_error(check_reported(p = ".01"), "Name the test first")
  expect_error(check_reported(test = "paired", tstat = "2.85"), "Unknown reported quantity")
  expect_error(check_reported(test = "nope", t = "2.85"), "not a test reprokit knows")
  # A regression names its coefficients; "lm" with a bare t is refused.
  expect_error(check_reported(test = "lm", t = "2.85"), "name them")
  # The range engine (no longer reached by a test name) refuses a handler with no relations.
  expect_error(check_handler("lm", t = "2.85"),
               "no relations to check.*Tests it can check: student, welch")
})

test_that("a confidence level is reported apart from the tails", {
  checked <- run_check("pearson", paper_pearson())
  expect_named(checked$variants, c("tail", "level"))
  fitting_levels <- checked$variants$level
  expect_equal(fitting_levels$variant, c("0.90", "0.95", "0.99"))
  expect_equal(fitting_levels$variant[fitting_levels$fits], "0.95")
  out <- paste(utils::capture.output(print(checked)), collapse = "\n")
  expect_match(out, "Variants that fit: two-sided, one-sided (less)\n", fixed = TRUE)
  expect_match(out, "Confidence levels that fit: 95%\n", fixed = TRUE)
  tails_only <- do.call(check_reported, c(list(test = "pearson", variants = "less"),
                                          paper_pearson()[c("n", "r", "df", "p",
                                                            "ci_lower", "ci_upper")]))
  expect_equal(tails_only$variants$tail$variant, "less")
  expect_equal(tails_only$variants$level$variant[tails_only$variants$level$fits], "0.95")
  expect_true(tails_only$consistent)
})

test_that("a number with no relation reaching it is not checkable", {
  checked <- check_paired(n = "20", m = c("5.10", "4.20"), sd = c("1.80", "2.00"))
  expect_equal(status_of(checked, "m"), "not checkable")
})

test_that("r that reaches p only through an unreported t is coherent, not 'not checkable'", {
  ok <- check_pearson(r = ".41", df = "28", p = ".024")
  expect_equal(status_of(ok, "r"), "coherent with the results")
  # df is a reported result, so p is checked against it, not recomputed from descriptives.
  expect_equal(status_of(ok, "p"), "coherent with the results")
  # n is not reported (it is only implied by df), so the descriptives cannot recompute p yet.
  expect_equal(ok$numbers$descriptives[ok$numbers$quantity == "p"], "unconfirmed")
  expect_equal(ok$numbers$descriptives_against[ok$numbers$quantity == "p"], "p_from_t (needs n)")
  expect_equal(ok$numbers$results[ok$numbers$quantity == "p"], "holds")
  expect_false("not checkable" %in% ok$numbers$status)
  bad <- check_pearson(r = ".41", df = "28", p = ".5")
  expect_equal(status_of(bad, "r"), "inconsistent")
  expect_equal(status_of(check_pearson(r = ".41", df = "28"), "r"), "not checkable")
  full <- check_pearson(r = ".41", n = "30", t = "2.39", df = "28", p = ".024")
  expect_equal(status_of(full, "r"), status_of(ok, "r"))
})

test_that("test = student or welch refuses a variants request for the other test", {
  args <- list(n = c("10", "10"), m = c("0.75", "2.33"), sd = c("1.79", "2.00"))
  expect_error(do.call(check_reported, c(list(test = "student", variants = "welch"), args)),
               class = "reprokit_error_input")
  expect_error(do.call(check_reported, c(list(test = "welch", variants = "student"), args)),
               class = "reprokit_error_input")
})

test_that("a range of implied n is printed as 'lower to upper'", {
  expect_identical(format_implied_input(list(lower = 30, upper = 30)), "30")
  expect_identical(format_implied_input(list(lower = 28, upper = 31)), "28 to 31")
})

test_that("numbers needed together get one grouped missing row and closing line", {
  paired <- check_reported("paired", n = "30", t = "2.1", df = "29", p = ".044")
  expect_equal(paired$missing$quantity, "m, sd, r")
  expect_equal(paired$missing$would_reach_level, 3L)
  expect_true(paired$missing$together)
  expect_match(capture.output(print(paired)),
               "Also report m, sd and r (together, to level 3) to make this fully checkable.",
               fixed = TRUE, all = FALSE)

  student <- check_reported("student", n = c("20", "20"), t = "2.1", df = "38", p = ".042")
  expect_equal(student$missing$quantity, "m, sd")
  expect_true(student$missing$together)
  expect_match(capture.output(print(student)),
               "Also report m and sd (together, to level 3)", fixed = TRUE, all = FALSE)

  # A single number that raises the level keeps the plain row; nothing is grouped.
  single <- check_reported("paired", n = "30", m = c("5.1", "4.2"), sd = c("1.1", "1.2"),
                           t = "2.1", df = "29", p = ".044")
  expect_false(any(single$missing$together))
  expect_equal(names(paired$missing), names(single$missing))

  # Typed sufficient_stats() takes its verdict from the additions, not from $missing.
  typed <- sufficient_stats("paired", n = "30", t = "2.1", df = "29", p = ".044")
  expect_equal(typed$verdict, "apa_plus_suffices")
})

test_that("the inconsistency caveat prints only when a number is inconsistent", {
  fine <- check_reported("paired", n = "30", t = "2.1", df = "29", p = ".044")
  expect_false(any(grepl("An inconsistency shows", capture.output(print(fine)))))
  bad <- check_reported("paired", n = "30", t = "2.1", df = "29", p = ".9")
  expect_true(any(bad$numbers$status == "inconsistent"))
  expect_true(any(grepl("An inconsistency shows", capture.output(print(bad)))))
})

test_that("the smallest joint set is the one a search over every combination finds", {
  reference <- function(handler, reported, level, candidates) {
    for (size in seq_len(min(4L, length(candidates)))[-1L]) {
      sets <- utils::combn(candidates, size, simplify = FALSE)
      reached <- vapply(sets, function(set) coverage_level(handler, c(reported, set)), integer(1))
      if (any(reached > level)) {
        best <- which(reached == max(reached))[1L]
        return(list(set = sets[[best]], level = reached[[best]]))
      }
    }
    NULL
  }
  set.seed(7)
  for (name in handlers()) {
    h <- get_handler(name)
    named <- unlist(lapply(h$relations, function(r) c(r$inputs, r$output)))
    pool <- unique(c(h$apa, h$sufficient, named))
    for (i in 1:15) {
      reported <- sample(pool, sample(0:min(4L, length(pool)), 1L))
      level <- coverage_level(h, reported)
      candidates <- setdiff(union(h$apa, h$sufficient), reported)
      candidates <- c(intersect(h$sufficient, candidates), setdiff(candidates, h$sufficient))
      # missing_numbers() asks for a joint set only when no single candidate raises the level
      alone <- vapply(candidates, function(q) coverage_level(h, c(reported, q)), integer(1))
      if (any(alone > level)) next
      expect_identical(smallest_joint_set(h, reported, level, candidates),
                       reference(h, reported, level, candidates))
    }
  }
})
