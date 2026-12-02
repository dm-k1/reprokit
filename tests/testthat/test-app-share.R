# "I can't share my data".

use_app()

test_that("every share test builds a formula reprokit accepts", {
  sleep <- datasets::sleep
  wide <- data.frame(a = sleep$extra[1:10], b = sleep$extra[11:20],
                     c = rev(sleep$extra[1:10]))
  counts <- data.frame(
    x = rep(c("yes", "no"), c(30, 30)),
    y = rep(c("a", "b", "a", "b"), c(18, 12, 9, 21))
  )
  two_way <- data.frame(
    score = c(datasets::warpbreaks$breaks),
    wool = datasets::warpbreaks$wool,
    tension = datasets::warpbreaks$tension
  )
  cases <- list(
    independent = list(sleep, c(outcome = "extra", group = "group"), "welch"),
    one_sample = list(sleep, c(outcome = "extra"), "one_sample"),
    paired = list(wide, c(first = "a", second = "b"), "paired"),
    oneway = list(datasets::PlantGrowth,
                  c(outcome = "weight", group = "group"), "oneway"),
    factorial = list(two_way,
                     c(outcome = "score", factor_a = "wool",
                       factor_b = "tension"), "factorial"),
    pearson = list(datasets::mtcars, c(x = "mpg", y = "wt"), "pearson"),
    chisq = list(counts, c(row = "x", col = "y"), "chisq"),
    gof = list(counts, c(category = "y"), "gof")
  )
  for (id in names(cases)) {
    case <- cases[[id]]
    s <- share_verdict(share_formula(id, case[[2L]]),
                       list(data = case[[1L]], test = case[[3L]]))
    expect_s3_class(s, "reprokit_sufficient_stats")
    # Any verdict reprokit can give that lets summaries stand in for the
    # data; the names themselves may change between reprokit versions.
    v <- share_view(s)
    expect_true(v$verdict %in% reprokit::verdicts(), info = id)
    expect_true(appendix_possible(v$verdict), info = id)
  }
  mediation <- share_verdict(
    share_formula("mediation", c(y = "c", x = "a")),
    list(data = wide, test = "mediation", mediator = "b")
  )
  expect_s3_class(mediation, "reprokit_sufficient_stats")
})

test_that("every practice dataset gets the verdict its answer describes", {
  for (item in practice$share) {
    a <- item$analysis
    s <- share_verdict(share_formula(a$test, unlist(a$columns)),
                       list(data = item$data, test = a$version))
    expect_identical(s$verdict, item$expected_verdict, info = item$id)
    expect_true(all(names(item$codebook) %in% names(item$data)),
                info = item$id)
  }
})

test_that("the appendix waits for a declared effect size", {
  item <- practice$share[["share-01-school-anxiety"]]
  s <- share_verdict(share_formula("oneway", unlist(item$analysis$columns)),
                     list(data = item$data, test = "oneway"))
  expect_true(appendix_choice_specs(s$handler)$convention$required)
  lines <- share_appendix(s, "Consent did not cover sharing.",
                          list(convention = "eta2", ss_type = NULL))
  expect_s3_class(lines, "reprokit_appendix")
  expect_true(any(grepl("Consent did not cover", lines, fixed = TRUE)))
})

test_that("input problems are explained before reprokit is called", {
  d <- datasets::PlantGrowth
  expect_match(column_problem("independent", d,
                              c(outcome = "weight", group = "group")),
               "exactly 2")
  expect_match(column_problem("paired", d,
                              c(first = "weight", second = "weight")),
               "different column")
  expect_match(column_problem("oneway", d,
                              c(outcome = "weight", group = "gone")),
               "again")
})

test_that("column guesses prefer groups with few levels", {
  d <- data.frame(id = factor(1:20), arm = rep(c("a", "b"), 10), y = 1:20)
  expect_identical(default_column(d, "group"), "arm")
  expect_identical(default_column(d, "numeric"), "y")
})

test_that("a practice card loads its dataset and analysis, not a reason", {
  item <- practice$share[["share-03-night-shift"]]
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = item$id, test = "paired")
    expect_identical(preset()$columns$first, "lapses_after_day")
    expect_identical(preset()$version, "paired")
    expect_identical(dataset(), item$data)
  })
  # The authors' reason stays in the card's story; the reason box is never filled for the student.
  code <- paste(deparse(body(mod_share_server)), collapse = "\n")
  expect_false(grepl("item\\$(scenario_reason|sharing_reason)", code))
})

test_that("a version left over from another test is ignored", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = "share-01-school-anxiety",
                      test = "oneway", version = "welch",
                      col_outcome = "anxiety_after", col_group = "programme")
    expect_identical(analysis()$args$test, "oneway")
  })
})

test_that("the verdict comes without a reason, and with one", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = "share-01-school-anxiety",
                      test = "oneway", col_outcome = "anxiety_after",
                      col_group = "programme", sharing_reason = "",
                      threshold = 5, go = 1)
    expect_true(fresh())
    expect_true(appendix_possible(share_view(result())$verdict))
    session$setInputs(sharing_reason = "No consent.", go = 2)
    expect_true(fresh())
  })
})

test_that("the appendix comes without a reason and carries reprokit's warning", {
  item <- practice$share[["share-01-school-anxiety"]]
  s <- share_verdict(share_formula("oneway", unlist(item$analysis$columns)),
                     list(data = item$data, test = "oneway"))
  for (reason in list("", "   ", NULL)) {
    lines <- share_appendix(s, reason, list(convention = "eta2"))
    expect_s3_class(lines, "reprokit_appendix")
    expect_true(any(grepl("not stated by the author", lines, fixed = TRUE)))
    notes <- attr(lines, "reprokit_warnings")
    expect_length(notes, 1L)
    expect_match(notes, "sharing_reason", fixed = TRUE)
    html <- as.character(appendix_warnings_ui(lines, txt("share")))
    expect_match(html, notes, fixed = TRUE)
  }
  stated <- share_appendix(s, "Consent did not cover sharing.",
                           list(convention = "eta2"))
  expect_length(attr(stated, "reprokit_warnings"), 0L)
  expect_null(appendix_warnings_ui(stated, txt("share")))
})

test_that("a semicolon CSV with decimal commas is read", {
  skip_if_not_installed("withr")
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("score;cond",
               paste0(c("1,5", "2,1", "3,0", "2,2", "1,9", "2,8"), ";a"),
               paste0(c("3,5", "4,1", "3,9", "4,2", "3,3", "4,8"), ";b")),
             path)
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "csv", csv = list(datapath = path), sep = ";",
                      dec = ",")
    expect_true(is.numeric(dataset()$score))
  })
})

test_that("Clear the dataset empties the data, the reason and the results", {
  skip_if_not_installed("withr")
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(datasets::PlantGrowth, path, row.names = FALSE)
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "csv", csv = list(datapath = path), sep = ",",
                      dec = ".", test = "oneway", col_outcome = "weight",
                      col_group = "group", sharing_reason = "No consent.",
                      threshold = 5, go = 1)
    expect_true(fresh())
    expect_false(is.null(dataset()))
    session$setInputs(clear = 1)
    expect_false(fresh())
    expect_null(result())
    expect_null(csv_file())
    expect_null(dataset())
    expect_match(as.character(output$data$html), "Choose a file")
  })
})

test_that("a saved model is checked with the chosen threshold", {
  skip_if_not_installed("withr")
  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(stats::aov(weight ~ group, data = datasets::PlantGrowth), path)
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "rds", model = list(datapath = path),
                      sharing_reason = "No consent.", threshold = 11, go = 1)
    expect_true(fresh())
    expect_identical(share_view(result())$disclosure$threshold, 11)
  })
})

test_that("the sums of squares menu preselects reprokit's default, then lists each type", {
  rows <- reprokit::conventions("anova_factorial")
  rows <- rows[rows$choice == "ss_type", ]
  default <- rows$code[rows$default]
  expect_identical(default, "III")
  expect_identical(convention_default("anova_factorial", "ss_type"), default)
  # Handlers without a default (effect-size conventions with several codes) select nothing.
  expect_identical(convention_default("t_paired"), "")
  words <- txt("share")
  choices <- convention_choices("anova_factorial", "ss_type", words$default_label)
  expect_identical(unname(choices), c("", rows$code))
  expect_identical(names(choices)[1],
                   paste0(rows$label[rows$default], " (", words$default_label, ")"))
  expect_identical(names(choices)[-1], rows$label)
  specs <- appendix_choice_specs("anova_factorial")
  html <- as.character(appendix_choice_inputs(NS("s"), "anova_factorial", specs, words))
  menu <- regmatches(html, regexpr("<select id=\"s-ss_type\".*?</select>", html))
  expect_length(menu, 1L)
  expect_match(menu, paste0("<option value=\"\" selected>[^<]*", words$default_label))
  expect_equal(lengths(regmatches(menu, gregexpr("selected", menu))), 1L)
  expect_false(grepl(words$not_declared, menu, fixed = TRUE))
  # The effect-size menu still starts at "not declared".
  expect_match(html, paste0("value=\"\" selected>", words$not_declared))
})

test_that("an untouched sums of squares menu gives reprokit's default label, an explicit III does not", {
  s <- share_verdict(y ~ a * b, list(data = factorial_unbalanced(), test = "factorial"))
  expect_false(inherits(s, "error"))
  reason <- "Consent did not cover sharing."
  untouched <- share_appendix(s, reason, list(ss_type = ""))
  declared <- share_appendix(s, reason, list(ss_type = "III"))
  expect_s3_class(untouched, "reprokit_appendix")
  marker <- "reprokit default, not stated by the author"
  expect_true(any(grepl(marker, untouched, fixed = TRUE)))
  expect_false(any(grepl(marker, declared, fixed = TRUE)))
  expect_true(any(grepl("| SS type | type III |", declared, fixed = TRUE)))
})
