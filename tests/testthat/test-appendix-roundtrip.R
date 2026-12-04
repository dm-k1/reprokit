# The appendix is checked at the numbers it prints (ADR 0040): every test type, on its
# practice dataset and on simulated data, at the default digits and at the lowest digits
# appendix() allows, must pass check_reported() on exactly the strings it prints.

practice_data <- function(file) {
  path <- system.file("app", "practice", "data", file, package = "reprokit")
  if (!nzchar(path)) testthat::skip("the practice datasets are not installed")
  utils::read.csv(path)
}

# Each case builds the sufficient statistics from a data frame, so that the same analysis
# runs on the practice dataset and on a simulated one of the same shape.
roundtrip_cases <- function() {
  sim <- function(n = 150) {
    set.seed(40)
    g <- factor(rep(c("a", "b", "c"), length.out = n))
    h2 <- factor(rep(c("u", "v"), each = n / 2))
    x <- rnorm(n)
    z <- rnorm(n)
    m <- 0.5 * x + rnorm(n)
    y <- 0.4 * m + 0.2 * x + 0.3 * z + (g == "b") * 0.4 + rnorm(n)
    data.frame(g = g, h = h2, x = x, z = z, m = m, y = y, y2 = y + rnorm(n, sd = 0.5),
               cnt = factor(sample(c("p", "q", "r"), n, TRUE)),
               yes = factor(sample(c("no", "yes"), n, TRUE)),
               two = factor(rep(c("a", "b"), length.out = n)))
  }
  list(
    t_independent = list(
      practice = function() {
        sufficient_stats(comprehension ~ medium, data = practice_data("reading-medium.csv"),
                         test = "welch")
      },
      simulated = function() sufficient_stats(y ~ two, data = sim(), test = "student")
    ),
    t_paired = list(
      practice = function() {
        d <- practice_data("face-memory-training.csv")
        sufficient_stats(Pair(face_memory_before, face_memory_after) ~ 1, data = d,
                         test = "paired")
      },
      simulated = function() {
        sufficient_stats(Pair(y, y2) ~ 1, data = sim(), test = "paired")
      }
    ),
    t_one_sample = list(
      practice = function() {
        sufficient_stats(loneliness ~ 1, data = practice_data("first-year-loneliness.csv"),
                         test = "one_sample", mu = 4)
      },
      simulated = function() sufficient_stats(y ~ 1, data = sim(), test = "one_sample", mu = 0.1)
    ),
    anova_oneway = list(
      practice = function() {
        d <- practice_data("school-anxiety-programmes.csv")
        sufficient_stats(anxiety_after ~ programme, data = d, test = "oneway")
      },
      simulated = function() sufficient_stats(y ~ g, data = sim(), test = "oneway")
    ),
    anova_factorial = list(
      practice = function() {
        d <- practice_data("night-shift-attention.csv")
        sufficient_stats(lapses ~ shift * caffeine, data = d, test = "factorial")
      },
      simulated = function() sufficient_stats(y ~ g * h, data = sim(), test = "factorial")
    ),
    lm_simple = list(
      practice = function() {
        d <- practice_data("practice-sight-reading.csv")
        sufficient_stats(stats::lm(sight_reading ~ practice_hours, data = d))
      },
      simulated = function() sufficient_stats(stats::lm(y ~ x, data = sim()))
    ),
    lm_multiple = list(
      practice = function() {
        d <- practice_data("job-demands-burnout.csv")
        sufficient_stats(stats::lm(burnout ~ workload + autonomy + support, data = d))
      },
      simulated = function() sufficient_stats(stats::lm(y ~ x + z + g, data = sim()))
    ),
    lm_moderation = list(
      practice = function() {
        d <- practice_data("stress-support-wellbeing.csv")
        sufficient_stats(stats::lm(wellbeing ~ stress * social_support, data = d))
      },
      simulated = function() sufficient_stats(stats::lm(y ~ x * z, data = sim()))
    ),
    mediation_simple = list(
      practice = function() {
        d <- practice_data("mindfulness-rumination-anxiety.csv")
        sufficient_stats(anxiety ~ mindfulness, data = d, test = "mediation",
                         mediator = "rumination")
      },
      simulated = function() {
        sufficient_stats(y ~ x, data = sim(), test = "mediation", mediator = "m")
      }
    ),
    chisq_independence = list(
      practice = function() {
        sufficient_stats(~ reminder + attendance, data = practice_data("reminder-attendance.csv"),
                         test = "chisq")
      },
      simulated = function() sufficient_stats(~ cnt + yes, data = sim(), test = "chisq")
    ),
    chisq_gof = list(
      practice = function() {
        sufficient_stats(~ room, data = practice_data("study-rooms.csv"), test = "gof")
      },
      simulated = function() sufficient_stats(~ cnt, data = sim(), test = "gof")
    )
  )
}

# The numbers that are not checkable for a test: the ones its handler declares, plus the
# work still to do (none).
expected_not_checkable <- function(name) {
  h <- reprokit:::get_handler(name)
  gaps <- work_to_do[[name]]  # nolint: object_usage_linter.
  # character(): setequal needs a vector even when nothing is declared.
  unique(c(character(), names(h$not_checkable), gaps))
}

roundtrip_extras_all <- function(name) names(reprokit:::get_handler(name)$extras)

test_that("every test type passes the round trip at the printed precision", {
  for (name in names(roundtrip_cases())) {
    for (source in c("practice", "simulated")) {
      s <- roundtrip_cases()[[name]][[source]]()
      expect_identical(s$handler, name, info = paste(name, source))
      for (digits in list(c(2L, 4L), c(1L, 1L))) {
        info <- paste(name, source, "digits", digits[1L], "and", digits[2L])
        build <- function() {
          appendix(s, sharing_reason = "Testing.", digits = digits[1L],
                   digits_added = digits[2L], extra = roundtrip_extras_all(name))
        }
        out <- expect_no_error(suppressWarnings(build()), message = info)
        check <- attr(out, "check")
        expect_false(any(check$status %in% c("inconsistent", "not reproducible")), info = info)
        expect_true(all(check$status %in% c("verified", "coherent with the descriptives",
                                            "coherent with the results", "not checkable")),
                    info = info)
        open <- unique(reprokit:::quantity_base(check$quantity[check$status == "not checkable"]))
        expect_setequal(open, expected_not_checkable(name))
        # Every number that is not checkable says why.
        expect_false(anyNA(check$reason[check$status == "not checkable"]), info = info)
      }
    }
  }
})

test_that("the appendix says it passed and gives the runnable call with the printed values", {
  s <- sufficient_stats(y ~ g, data = {
    set.seed(3)
    data.frame(y = rnorm(90), g = factor(rep(c("a", "b", "c"), 30)))
  }, test = "oneway")
  out <- suppressWarnings(appendix(s, sharing_reason = "Testing."))
  text <- paste(unclass(out), collapse = "\n")
  expect_match(text, "Check at the printed precision", fixed = TRUE)
  expect_match(text, "passed reprokit's `check_reported()` at the precision printed",
               fixed = TRUE)
  expect_match(text, "check_reported(\n  test = \"oneway\"", fixed = TRUE)
  # The call is runnable, and holds the strings printed in the tables above it.
  code <- sub("(?s).*```r\n(.*?)\n```.*", "\\1", text, perl = TRUE)
  expect_s3_class(eval(parse(text = code)), "reprokit_check")
  printed <- unlist(regmatches(code, gregexpr("\"[^\"]+\"", code)))
  for (value in setdiff(gsub("\"", "", printed), c("oneway", "< .001"))) {
    expect_true(grepl(value, text, fixed = TRUE), info = value)
  }
})

test_that("numbers that do not add up stop the appendix with a neutral message", {
  s <- sufficient_stats(y ~ 1, data = data.frame(y = c(1, 2, 4, 5, 7, 9, 10, 12, 3, 6, 8, 11)),
                        test = "one_sample")
  # A check result that finds a number inconsistent (the numbers as printed cannot).
  failing <- function(...) {
    structure(list(numbers = data.frame(
      quantity = "p", reported = ".50", status = "inconsistent",
      checked_against = "p_from_t", stringsAsFactors = FALSE
    )), class = "reprokit_check")
  }
  local_mocked_bindings(check_reported = failing)
  err <- expect_error(suppressWarnings(appendix(s, sharing_reason = "Testing.")),
                      class = "reprokit_error_roundtrip")
  expect_s3_class(err, "reprokit_error")
  msg <- conditionMessage(err)
  expect_match(msg, "Something does not add up", fixed = TRUE)
  expect_match(msg, "p = .50 (p_from_t)", fixed = TRUE)
  # The input comes first, and no fault of reprokit is suggested.
  expect_lt(regexpr("input", msg, fixed = TRUE), regexpr("bug", msg, fixed = TRUE))
  expect_match(msg, "If you think this is a bug, please report it.", fixed = TRUE)
  expect_no_match(msg, "reprokit (is wrong|made a mistake|has a bug)")
})

test_that("a call that check_reported() itself refuses counts as a failure", {
  s <- sufficient_stats(y ~ 1, data = data.frame(y = c(1, 2, 4, 5, 7, 9, 10, 12, 3, 6, 8, 11)),
                        test = "one_sample")
  local_mocked_bindings(check_reported = function(...) stop("refused"))
  expect_error(suppressWarnings(appendix(s, sharing_reason = "Testing.")),
               class = "reprokit_error_roundtrip")
})

test_that("appendix() takes digits of at least 1", {
  s <- sufficient_stats(y ~ 1, data = data.frame(y = c(1, 2, 4, 5, 7, 9, 10, 12, 3, 6, 8, 11)),
                        test = "one_sample")
  expect_error(appendix(s, sharing_reason = "Testing.", digits = 0), class = "reprokit_error_input")
  expect_error(appendix(s, sharing_reason = "Testing.", digits_added = 1.5),
               class = "reprokit_error_input")
})

test_that("the regression family's R squared convention is never passed to the check", {
  h <- reprokit:::get_handler("lm_multiple")
  variants <- reprokit:::roundtrip_variants(h, list(level = 0.99, convention = "adj_r2"))
  expect_identical(variants, "0.99")
  no_inconsistent <- function(model, choices) {
    out <- suppressWarnings(appendix(model, sharing_reason = "Testing.", choices = choices))
    check <- attr(out, "check")
    expect_false(any(check$status %in% c("inconsistent", "not reproducible")))
  }
  no_inconsistent(stats::lm(mpg ~ wt + hp + am, datasets::mtcars),
                  list(level = 0.99, convention = "adj_r2"))
  no_inconsistent(stats::lm(mpg ~ wt, datasets::mtcars),
                  list(level = 0.99, convention = "adj_r2"))
  no_inconsistent(stats::lm(mpg ~ wt * hp, datasets::mtcars),
                  list(level = 0.95, convention = "r2"))
})

test_that("the check call passes every printed mean, so the levels reach the descriptives", {
  mt <- datasets::mtcars
  mt$hp2 <- mt$hp / 100
  models <- list(simple = stats::lm(mpg ~ wt, mt), multiple = stats::lm(mpg ~ wt + hp2, mt),
                 moderation = stats::lm(mpg ~ wt * hp2, mt))
  for (model in models) {
    out <- suppressWarnings(appendix(model, sharing_reason = "Testing."))
    call <- attr(out, "check")
    expect_true(any(startsWith(call$quantity, "m:")))
    b <- startsWith(call$quantity, "b")
    expect_true(all(call$status[b] == "coherent with the descriptives"))
  }
  simple <- suppressWarnings(appendix(models$simple, sharing_reason = "Testing."))
  counts <- table(attr(simple, "check")$status)
  expect_identical(unname(counts[["coherent with the descriptives"]]) > 6L, TRUE)
  expect_match(paste(simple, collapse = "\n"), "m = c\\(\"3.22\", \"20.09\"\\)")
})

test_that("the correlation note is true per test", {
  sleep_wide <- data.frame(drug1 = datasets::sleep$extra[datasets::sleep$group == 1],
                           drug2 = datasets::sleep$extra[datasets::sleep$group == 2])
  stats <- sufficient_stats(Pair(drug1, drug2) ~ 1, data = sleep_wide, test = "paired")
  paired <- suppressWarnings(appendix(stats, sharing_reason = "Testing."))
  expect_match(paste(paired, collapse = "\n"), "Correlations are what APA does not ask for")
  reg <- suppressWarnings(appendix(stats::lm(mpg ~ wt, datasets::mtcars),
                                   sharing_reason = "Testing."))
  note <- grep("Summary statistics cannot replace", reg, value = TRUE)
  expect_length(note, 1L)
  expect_false(grepl("APA does not ask for", note))
})
