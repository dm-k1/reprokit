# "Does this paper add up?": the form engine and the module.

use_app()

test_that("an independent-groups check tries both versions", {
  reported <- list(n = c("34", "33"), m = c("41.3", "47.6"),
                   sd = c("9.8", "10.4"), t = "-2.55", df = "65", p = ".013")
  out <- check_numbers("independent", reported)
  expect_named(out$fits, c("student", "welch"))
  expect_true(out$fits[["student"]])
  claimed <- check_numbers("independent", reported, claimed = "welch")
  expect_identical(claimed$claimed, "welch")
  expect_true(claimed$result$consistent)
})

test_that("the version shown follows the claim, then the fit", {
  expect_identical(pick_version(c(student = TRUE, welch = FALSE), ""),
                   "student")
  expect_identical(pick_version(c(student = TRUE, welch = TRUE), "welch"),
                   "welch")
  expect_identical(pick_version(c(student = FALSE, welch = FALSE), ""),
                   "welch")
})

test_that("practice YAML becomes check_reported() input", {
  raw <- list(n = list(c("1", "2"), c("3", "4")), b = list(x = "1.5"),
              m = c("5", "6"))
  out <- parse_reported(raw)
  expect_true(is.matrix(out$n))
  expect_identical(out$n[2, 1], "3")
  expect_identical(out$b, c(x = "1.5"))
  expect_identical(out$m, c("5", "6"))
})

test_that("the form collects cells, tables, coefficients and arguments", {
  spec <- test_entry("factorial")$check
  input <- list(arg_effect = "B", num_f = " 3.1 ")
  for (i in 1:2) for (j in 1:2) {
    input[[paste0("mat_n_", i, "_", j)]] <- "10"
  }
  out <- collect_form(input, spec, list(rows = 2L, cols = 2L))
  expect_null(out$problem)
  expect_identical(dim(out$reported$n), c(2L, 2L))
  expect_identical(out$reported$f, "3.1")
  expect_identical(out$args$effect, "B")

  lm_spec <- test_entry("lm")$check
  input <- list(term_name_1 = "sleep", term_name_2 = "support",
                term_b_1 = "-1.66", term_b_2 = "-1.94", arg_k = 2)
  out <- collect_form(input, lm_spec, list(terms = 2L))
  expect_identical(out$reported$b, c(sleep = "-1.66", support = "-1.94"))
  expect_identical(out$args$k, 2L)
})

test_that("half-filled rows and nameless coefficients are explained", {
  spec <- test_entry("independent")$check
  out <- collect_form(list(cell_n_1 = "10", cell_n_2 = ""), spec,
                      list(cells = 2L))
  expect_match(out$problem, "every group")

  lm_spec <- test_entry("lm")$check
  out <- collect_form(list(term_b_1 = "1.2", term_name_1 = ""), lm_spec,
                      list(terms = 2L))
  expect_match(out$problem, "name")
})

test_that("goodness of fit passes the expected proportions as numbers", {
  spec <- test_entry("gof")$check
  input <- list(cell_n_1 = "20", cell_n_2 = "30", cell_p0_1 = ".4",
                cell_p0_2 = ".6")
  out <- collect_form(input, spec, list(cells = 2L), "gof")
  expect_identical(out$args$p0, c(0.4, 0.6))
  expect_identical(out$args$dims, 2L)
})

test_that("an example fills the form for its own test only", {
  testServer(mod_check_server, {
    session$setInputs(test = "independent")
    session$setInputs(example = 1)
    expect_identical(current_fill()$reported$t, "-1.86")
    session$setInputs(test = "oneway")
    expect_null(current_fill())

    session$setInputs(example = 2)
    expect_identical(shape()$cells, length(current_fill()$reported$n))
    groups <- length(current_fill()$reported$n)
    session$setInputs(shape_cells = as.character(groups + 1L))
    expect_null(filled())
  })
})

test_that("pressing Check runs reprokit on the form", {
  testServer(mod_check_server, {
    session$setInputs(test = "paired", claim_tail = "", num_n = "20",
                      cell_m_1 = "5.1", cell_m_2 = "4.6", cell_sd_1 = "1.2",
                      cell_sd_2 = "1.1", num_t = "2.85", num_df = "19",
                      num_p = ".010", arg_mu = 0, go = 1)
    expect_true(fresh())
    expect_true(outcome()$result$consistent)
    expect_identical(outcome()$result$missing$quantity, "r")
  })
})

test_that("both t-test versions show among the choices that fit", {
  reported <- list(n = c("34", "33"), m = c("41.3", "47.6"),
                   sd = c("9.8", "10.4"), t = "-2.55", df = "65", p = ".013")
  out <- check_numbers("independent", reported)
  html <- as.character(check_choices_ui(out, list()))
  expect_match(html, "Student&#39;s t|Student's t")
  expect_false(grepl("Technical output", html))
  expect_match(html, "Welch&#39;s t|Welch's t")
})

test_that("the numbers table shows the two checks, each with an outcome word and its reason", {
  welch <- function(...) {
    reported <- list(n = c("10", "10"), m = c("0.75", "2.33"), sd = c("1.79", "2.00"),
                     t = "-1.86", df = "17.78", p = "0.079")
    check_numbers("independent", utils::modifyList(reported, list(...)), claimed = "welch")
  }
  html <- function(out) as.character(check_numbers_table(out$result$numbers))
  ok <- html(welch())
  expect_match(ok, "From the descriptives", fixed = TRUE)
  expect_match(ok, "Against the other results", fixed = TRUE)
  expect_match(ok, "Holds", fixed = TRUE)
  expect_no_match(ok, "Fails", fixed = TRUE)
  # The chain in words, not codes.
  expect_match(ok, "p from t and df, with t from n, M and SD", fixed = TRUE)
  expect_no_match(ok, "t_from_descriptives", fixed = TRUE)
  # p fits the reported t and df, not the descriptives: fails with the range they give.
  off <- html(welch(t = "-2.50", df = "17.78", p = "0.022"))
  expect_match(off, "Fails", fixed = TRUE)
  expect_match(off, "Holds", fixed = TRUE)
  expect_match(off, "gives -?[0-9.]+ to -?[0-9.]+")
  # What was not checked reads as words too.
  paired <- check_view(reprokit::check_reported(
    "paired", n = "10", m = c("0.75", "2.33"), sd = c("1.79", "2.00"), t = "-4.06",
    df = "9", p = ".003"
  ))
  html_paired <- as.character(check_numbers_table(paired$numbers))
  expect_match(html_paired, "Unconfirmed", fixed = TRUE)
  expect_match(html_paired, "(needs r)", fixed = TRUE)
  # An older reprokit result without the two columns still draws.
  old <- unclass(reprokit::check_reported("paired", n = "10", m = c("0.75", "2.33"),
                                          sd = c("1.79", "2.00")))
  old$numbers <- old$numbers[, c("quantity", "reported", "status", "checked_against")]
  expect_match(as.character(check_numbers_table(check_view(old)$numbers)), "Not checked",
               fixed = TRUE)
})

# Complementary statistics ----------------------------------------------------

# The form for a test, as HTML, with every box empty.
form_html <- function(test) {
  spec <- test_entry(test)$check
  as.character(check_form_ui(NS("x"), spec, form_shape(spec, list(), NULL),
                             \(id, from_fill, default = "") default, test))
}

test_that("each test shows the complementary boxes reprokit lists for it", {
  has <- function(html, id) grepl(paste0("id=\"x-", id, "\""), html, fixed = TRUE)
  heading <- "Complementary statistics"

  independent <- form_html("independent")
  expect_match(independent, heading, fixed = TRUE)
  expect_true(has(independent, "num_eta2") && has(independent, "num_omega2"))

  # Paired t: the addition r, with its reason, after the APA boxes.
  paired <- form_html("paired")
  expect_true(has(paired, "num_r"))
  expect_match(paired, "spread of the difference scores", fixed = TRUE)
  expect_lt(regexpr(heading, paired, fixed = TRUE)[[1L]],
            regexpr("id=\"x-num_r\"", paired, fixed = TRUE)[[1L]])
  expect_lt(regexpr("id=\"x-num_t\"", paired, fixed = TRUE)[[1L]],
            regexpr(heading, paired, fixed = TRUE)[[1L]])

  # One-way ANOVA: eta squared is APA, omega squared is not.
  oneway <- form_html("oneway")
  expect_true(has(oneway, "num_omega2"))
  expect_equal(lengths(gregexpr("id=\"x-num_eta2\"", oneway, fixed = TRUE)), 1L)

  # Counts: expected proportions are one box per category.
  gof <- form_html("gof")
  expect_true(has(gof, "cell_p0_1") && has(gof, "cell_n_1"))
  expect_false(grepl(heading, form_html("chisq"), fixed = TRUE))

  # Coefficients and the regressions of a mediation have their own rows.
  lm_simple <- form_html("lm_simple")
  expect_true(has(lm_simple, "term_beta_1") && has(lm_simple, "mom_r_2_1"))
  expect_false(has(lm_simple, "num_r"))
  mediation <- form_html("mediation")
  expect_true(has(mediation, "term_r2_3") && has(mediation, "term_f_1"))
  expect_false(has(mediation, "term_r2_4"))

  # A test with none shows no block.
  expect_false(grepl(heading, form_html("one_sample"), fixed = TRUE))
})

test_that("every box the form offers is one check_reported() takes", {
  for (id in names(app_store$tests)) {
    handler <- reprokit:::get_handler(test_entry(id)$handler)
    taken <- c(reprokit:::applicable_quantities(handler), "p0")
    expect_true(all(offered_quantities(id) %in% taken), info = id)
  }
})

test_that("a filled complementary box is collected and checked", {
  spec <- test_entry("paired")$check
  input <- list(num_n = "20", cell_m_1 = "5.1", cell_m_2 = "4.6",
                cell_sd_1 = "1.2", cell_sd_2 = "1.1", num_t = "2.85",
                num_df = "19", num_p = ".010", num_r = ".50", arg_mu = 0)
  got <- collect_form(input, spec, list(cells = 2L), "paired")
  expect_identical(got$reported$r, ".50")
  out <- check_numbers("paired", got$reported, got$args)
  expect_false(inherits(out, "error"))

  # Per-coefficient and per-regression values keep their names.
  got <- collect_form(list(term_name_1 = "x", term_b_1 = "1.2",
                           term_beta_1 = ".4"),
                      test_entry("lm_simple")$check, list(terms = 1L),
                      "lm_simple")
  expect_identical(got$reported$beta, c(x = ".4"))
  got <- collect_form(list(term_r2_1 = ".3", term_r2_3 = ".5"),
                      test_entry("mediation")$check, list(terms = 4L),
                      "mediation")
  expect_identical(got$reported$r2, c(a = ".3", c = ".5"))
})

test_that("a quantity the test does not take never reaches check_reported()", {
  welch <- list(n = c("34", "33"), m = c("41.3", "47.6"),
                sd = c("9.8", "10.4"), t = "-2.55", df = "65", p = ".013")
  # The app drops it ...
  out <- check_numbers("independent", c(welch, list(beta = ".2", chisq = "1")))
  expect_false(inherits(out, "error"))
  # ... and reprokit rejects it, listing what the test takes.
  err <- tryCatch(
    do.call(reprokit::check_reported, c(list("welch"), welch, list(beta = ".1"))),
    error = identity
  )
  expect_s3_class(err, "reprokit_error_input")
  expect_match(conditionMessage(err), "omega2", fixed = TRUE)
})

test_that("in the app, a filled paired r is checked, not rejected", {
  testServer(mod_check_server, {
    session$setInputs(test = "paired", claim_tail = "", num_n = "20",
                      cell_m_1 = "5.1", cell_m_2 = "4.6", cell_sd_1 = "1.2",
                      cell_sd_2 = "1.1", num_t = "2.85", num_df = "19",
                      num_p = ".010", num_r = ".50", arg_mu = 0, go = 1)
    expect_true(fresh())
    expect_false(inherits(outcome(), "error"))
    numbers <- outcome()$result$numbers
    expect_true(nzchar(numbers$status[numbers$quantity == "r"]))
    expect_false("r" %in% outcome()$result$missing$quantity)
  })
})

# The variables table and the correlation grid ---------------------------------

test_that("the grid is sized by the predictors, with an optional X-Z row", {
  has <- function(html, id) grepl(paste0("id=\"x-", id, "\""), html, fixed = TRUE)
  # Simple regression: the grid is the single r.
  simple <- form_html("lm_simple")
  expect_true(has(simple, "mom_r_2_1") && !has(simple, "mom_r_3_1"))
  # Multiple regression: sized by the shape input.
  spec <- test_entry("lm")$check
  three <- as.character(check_form_ui(NS("x"), spec, list(terms = 3L),
                                      \(id, from_fill, default = "") default, "lm"))
  expect_true(has(three, "mom_r_4_3") && has(three, "mom_m_4"))
  # Moderation: X, Z, X-Z (optional) and the outcome; mediation: X, M, Y.
  moderation <- form_html("lm_moderation")
  expect_true(has(moderation, "mom_r_4_3"))
  expect_match(moderation, "X\u00b7Z (product term, optional)", fixed = TRUE)
  mediation <- form_html("mediation")
  expect_true(has(mediation, "mom_r_3_2") && !has(mediation, "mom_r_4_1"))
  # Every box has a label for screen readers.
  expect_match(simple, "Correlation of Outcome with Predictor", fixed = TRUE)
})

test_that("the grid feeds check_reported() and the check confirms the paper", {
  d <- mtcars[c("wt", "hp", "mpg")]
  two <- function(x) formatC(x, format = "f", digits = 2)
  r <- two(stats::cor(d))
  input <- list(term_name_1 = "wt", term_name_2 = "hp", shape_terms = "2",
                term_b_1 = "-3.88", term_b_2 = "-0.03", num_n = "32",
                mom_r_2_1 = r[2, 1], mom_r_3_1 = r[3, 1], mom_r_3_2 = r[3, 2])
  for (i in 1:3) {
    input[[paste0("mom_m_", i)]] <- two(mean(d[[i]]))
    input[[paste0("mom_sd_", i)]] <- two(stats::sd(d[[i]]))
  }
  spec <- test_entry("lm")$check
  got <- collect_form(input, spec, list(terms = 2L), "lm")
  expect_null(got$problem)
  expect_identical(names(got$reported$m), c("wt", "hp", "outcome (outcome)"))
  expect_identical(dimnames(got$reported$r)[[1L]], names(got$reported$m))
  out <- check_numbers("lm", got$reported, got$args)
  expect_false(inherits(out, "error"))
  numbers <- out$result$numbers
  expect_true("r:wt|hp" %in% numbers$quantity)
  expect_false(numbers$status[numbers$quantity == "b:wt"] == "unconfirmed")

  # Simple regression sends the single r; a half-filled column is explained.
  simple <- collect_form(list(term_name_1 = "x", mom_m_1 = "1", mom_m_2 = "2",
                              mom_sd_1 = "1", mom_sd_2 = "2", mom_r_2_1 = ".4"),
                         test_entry("lm_simple")$check, list(terms = 1L),
                         "lm_simple")
  expect_identical(simple$reported$r, ".4")
  half <- collect_form(list(term_name_1 = "x", mom_m_1 = "1"),
                       test_entry("lm_simple")$check, list(terms = 1L),
                       "lm_simple")
  expect_match(half$problem, "every variable")
})

test_that("a moderation without the X-Z row says the product term is needed", {
  d <- mtcars[c("wt", "hp", "mpg")]
  two <- function(x) formatC(x, format = "f", digits = 2)
  r <- two(stats::cor(d))
  fit <- summary(stats::lm(mpg ~ wt * hp, mtcars))
  testServer(mod_check_server, {
    input <- list(test = "lm_moderation", claim_tail = "", num_n = "32",
                  term_name_1 = "wt", term_name_2 = "hp", term_name_3 = "wt:hp",
                  term_b_1 = two(fit$coefficients[2, 1]),
                  num_r2 = two(fit$r.squared),
                  mom_r_2_1 = r[2, 1], mom_r_4_1 = r[3, 1], mom_r_4_2 = r[3, 2],
                  go = 1)
    for (i in c(1, 2, 4)) {
      input[[paste0("mom_m_", i)]] <- two(mean(d[[c(1, 2, NA, 3)[i]]]))
      input[[paste0("mom_sd_", i)]] <- two(stats::sd(d[[c(1, 2, NA, 3)[i]]]))
    }
    do.call(session$setInputs, input)
    expect_false(inherits(outcome(), "error"))
    expect_match(paste(outcome()$result$notes, collapse = " "), "product term")
    expect_match(as.character(check_notes_ui(outcome()$result)), "product term")
    numbers <- outcome()$result$numbers
    expect_true(all(numbers$status[numbers$quantity %in% c("b:wt", "r2")] ==
                      "unconfirmed"))
  })
})
