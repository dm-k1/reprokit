# "I can't share my data".

use_app()

# The practice datasets whose analysis uses this test.
datasets_for <- function(datasets, test) {
  datasets[vapply(datasets, \(x) identical(x$analysis$test, test), logical(1))]
}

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
    # A correlation cannot be reproduced from summaries: verdict, no appendix.
    expect_identical(appendix_possible(v$verdict), id != "pearson", info = id)
  }
  mediation <- share_verdict(
    share_formula("mediation", c(y = "c", x = "a")),
    list(data = wide, test = "mediation", mediator = "b")
  )
  expect_s3_class(mediation, "reprokit_sufficient_stats")
})

# The inputs a student sets for a practice dataset: the test, the dataset,
# the preset's columns and options (the columns step fills them in).
practice_inputs <- function(item, threshold = 5) {
  a <- item$analysis
  columns <- stats::setNames(as.list(unlist(a$columns)),
                             paste0("col_", names(a$columns)))
  c(list(source = "demo", test = a$test, demo = item$id, threshold = threshold,
         sharing_reason = ""),
    if (!is.null(a$mu)) list(mu = a$mu), columns)
}

test_that("every practice dataset gets the verdict its answer describes", {
  for (item in practice$share) {
    testServer(mod_share_server, args = list(datasets = practice$share), {
      do.call(session$setInputs, c(practice_inputs(item, 10), list(go = 1)))
      expect_true(fresh(), info = item$id)
      expect_false(inherits(result(), "error"), info = item$id)
      expect_identical(result()$verdict, item$expected_verdict, info = item$id)
      expect_true(all(names(item$codebook) %in% names(item$data)),
                  info = item$id)
    })
  }
})

test_that("every practice dataset passes the disclosure check at a threshold of 10", {
  # The Pearson dataset stores nothing to disclose: it has a verdict only.
  for (item in Filter(\(i) i$expected_verdict != "summaries_insufficient", practice$share)) {
    testServer(mod_share_server, args = list(datasets = practice$share), {
      do.call(session$setInputs, c(practice_inputs(item, 10), list(go = 1)))
      disclosure <- result()$disclosure
      expect_true(disclosure$passed, info = item$id)
      expect_identical(disclosure$threshold, 10, info = item$id)
      expect_length(disclosure$problems, 0L)
      expect_true(share_view(result())$disclosure$passed, info = item$id)
    })
  }
})

test_that("every test in the menu has exactly one practice dataset", {
  for (id in test_ids("check")) {
    expect_length(datasets_for(practice$share, id), 1L)
  }
  expect_setequal(
    vapply(practice$share, \(x) x$analysis$test, character(1)),
    test_ids("check")
  )
  expect_identical(sort(test_ids("share")), sort(test_ids("check")))
})

test_that("the regression tests have a CSV route that fits an lm", {
  expect_setequal(c("lm_simple", "lm", "lm_moderation"),
                  Filter(\(id) identical(test_entry(id)$share$fit, "lm"),
                         test_ids("share")))
  d <- datasets::mtcars
  fit <- fit_share_model(share_formula("lm_moderation",
                                       c(outcome = "mpg", x = "wt", moderator = "hp")), d)
  expect_identical(class(fit), "lm")
  expect_identical(names(stats::coef(fit)), c("(Intercept)", "wt", "hp", "wt:hp"))
  # The optional third predictor leaves its term out.
  two <- share_formula("lm", c(outcome = "mpg", predictor_1 = "wt",
                               predictor_2 = "hp"))
  expect_identical(deparse(two), "mpg ~ wt + hp")
  expect_s3_class(fit_share_model(stats::as.formula("mpg ~ nope"), d), "error")
})

test_that("each regression practice dataset gives a verdict and an appendix", {
  for (test_id in c("lm_simple", "lm", "lm_moderation")) {
    item <- datasets_for(practice$share, test_id)[[1L]]
    testServer(mod_share_server, args = list(datasets = practice$share), {
      do.call(session$setInputs, c(practice_inputs(item), list(go = 1)))
      expect_true(fresh(), info = test_id)
      call <- share_call()
      expect_identical(class(call$x), "lm", info = test_id)
      expect_identical(call$args, list())
      expect_true(appendix_possible(view()$verdict), info = test_id)
      convention <- list()
      lines <- share_appendix(result(), "No consent.", convention)
      expect_s3_class(lines, "reprokit_appendix")
      expect_identical(view()$handler,
                       c(lm_simple = "lm_simple", lm = "lm_multiple",
                         lm_moderation = "lm_moderation")[[test_id]])
    })
  }
})

test_that("an optional third predictor can be left empty", {
  item <- datasets_for(practice$share, "lm")[[1L]]
  testServer(mod_share_server, args = list(datasets = practice$share), {
    inputs <- practice_inputs(item)
    inputs$col_predictor_3 <- ""
    do.call(session$setInputs, c(inputs, list(go = 1)))
    expect_true(fresh())
    expect_identical(all.vars(formula(share_call()$x)),
                     c("burnout", "workload", "autonomy"))
  })
})

test_that("a picked practice dataset presets its test, columns and options", {
  for (item in practice$share) {
    testServer(mod_share_server, args = list(datasets = practice$share), {
      # testServer does not apply updateSelectInput(), so set the test as
      # the observer would.
      session$setInputs(source = "demo", demo = item$id,
                        test = item$analysis$test)
      expect_identical(preset()$columns, item$analysis$columns, info = item$id)
    })
  }
  item <- datasets_for(practice$share, "one_sample")[[1L]]
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = item$id, test = "one_sample")
    expect_equal(preset()$mu, 4)
    session$setInputs(test = "oneway")
    expect_null(preset())
  })
})

test_that("a note says the test and columns came from the practice dataset", {
  item <- practice$share[["share-04-school-anxiety"]]
  note <- txt("share", "preset_note")
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = item$id, test = "oneway")
    shown <- function() {
      grepl(note, paste(as.character(output$preset_note$html), collapse = ""),
            fixed = TRUE)
    }
    expect_true(shown())
    session$setInputs(test = "independent")
    expect_false(shown())
    session$setInputs(test = "oneway", source = "csv")
    expect_false(shown())
  })
})

test_that("the appendix waits for a declared effect size", {
  item <- practice$share[["share-04-school-anxiety"]]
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
  item <- practice$share[["share-02-face-memory"]]
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = item$id, test = "paired")
    expect_identical(preset()$columns$first, "face_memory_before")
    expect_identical(preset()$version, "paired")
    expect_identical(dataset(), item$data)
  })
  # The authors' reason stays in the card's story; the reason box is never filled for the student.
  code <- paste(deparse(body(mod_share_server)), collapse = "\n")
  expect_false(grepl("item\\$(scenario_reason|sharing_reason)", code))
})

test_that("a version left over from another test is ignored", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = "share-04-school-anxiety",
                      test = "oneway", version = "welch",
                      col_outcome = "anxiety_after", col_group = "programme")
    expect_identical(analysis()$args$test, "oneway")
  })
})

test_that("the verdict comes without a reason, and with one", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = "share-04-school-anxiety",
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
  item <- practice$share[["share-04-school-anxiety"]]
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

test_that("an untouched sums of squares menu gives the default label; explicit III does not", {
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

# Appendix extras ----------------------------------------------------------------

example_stats <- function(handler) {
  example <- reprokit:::get_handler(handler)$example()
  do.call(reprokit::sufficient_stats, c(list(example$x), example$args))
}

test_that("the extras offered are the ones the registry declares, with coverage labels", {
  for (handler in reprokit::handlers()) {
    if (is.null(reprokit:::get_handler(handler)$example)) next
    s <- example_stats(handler)
    offered <- appendix_extra_choices(s)
    # The family handler resolves to the model's own handler.
    declared <- names(reprokit:::get_handler(s$handler)$extras)
    expect_identical(unname(offered), as.character(declared), info = handler)
    # The labels are the coverage table's own, not the bare codes.
    table <- reprokit::coverage_table()
    cell <- table$extras[table$test == reprokit:::get_handler(s$handler)$analysis]
    if (length(offered) > 0L) {
      expect_identical(names(offered), strsplit(cell, ", ", fixed = TRUE)[[1L]],
                       info = handler)
    }
  }
  expect_identical(names(appendix_extra_choices(example_stats("t_independent"))),
                   c("eta2", "omega2"))
  expect_length(appendix_extra_choices(example_stats("t_paired")), 0L)
  expect_length(appendix_extra_choices(example_stats("t_one_sample")), 0L)
  expect_length(appendix_extra_choices(example_stats("chisq_independence")), 0L)
})

test_that("anything that is not a result with summaries offers no extras", {
  expect_length(appendix_extra_choices(simpleError("no")), 0L)
})

test_that("ticked extras are added to the appendix, unticked change nothing", {
  s <- share_verdict(extra ~ group, list(data = datasets::sleep, test = "welch"))
  reason <- "Consent did not cover sharing."
  plain <- share_appendix(s, reason, list(convention = "pooled"))
  with_extra <- share_appendix(s, reason, list(convention = "pooled"),
                               extra = c("eta2", "omega2"))
  expect_false(any(grepl("Additional numbers", plain, fixed = TRUE)))
  expect_true(any(grepl("Additional numbers", with_extra, fixed = TRUE)))
  expect_true(any(grepl("ω²", with_extra, fixed = TRUE)))
  expect_false(any(grepl("R²", with_extra, fixed = TRUE)))
  # The rest of the appendix is the same.
  expect_identical(unclass(plain)[1:10], unclass(with_extra)[1:10])
  bad <- share_appendix(s, reason, list(convention = "pooled"), extra = "nonsense")
  expect_s3_class(bad, "error")
})

test_that("the extras are checkboxes beside the choices, hidden when there are none", {
  words <- txt("share")
  t_stats <- example_stats("t_independent")
  html <- as.character(appendix_choice_inputs(
    NS("s"), "t_independent", appendix_choice_specs("t_independent"), words,
    appendix_extra_choices(t_stats)
  ))
  expect_match(html, "id=\"s-extra\"", fixed = TRUE)
  expect_match(html, words$extras_label, fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("type=\"checkbox\"", html))), 2L)
  # A test that offers no extras shows no box, and no label.
  none <- as.character(appendix_choice_inputs(
    NS("s"), "chisq_independence", appendix_choice_specs("chisq_independence"), words,
    appendix_extra_choices(example_stats("chisq_independence"))
  ))
  expect_false(grepl("s-extra", none, fixed = TRUE))
  expect_false(grepl(words$extras_label, none, fixed = TRUE))
  # Paired t: no extras and no choices (the label never appears).
  paired <- as.character(appendix_choice_inputs(
    NS("s"), "t_paired", appendix_choice_specs("t_paired"), words,
    appendix_extra_choices(example_stats("t_paired"))
  ))
  expect_false(grepl("s-extra", paired, fixed = TRUE))
  expect_false(grepl(words$extras_label, paired, fixed = TRUE))
  # A test with extras but no choices still shows the extras.
  lm_html <- as.character(appendix_choice_inputs(
    NS("s"), "lm_multiple", list(), words,
    appendix_extra_choices(example_stats("lm_multiple"))
  ))
  expect_match(lm_html, "s-extra", fixed = TRUE)
  expect_false(grepl(words$choices_none, lm_html, fixed = TRUE))
})

test_that("ticked extras reach the preview, and stale ones are dropped", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = "share-04-school-anxiety",
                      test = "oneway", col_outcome = "anxiety_after",
                      col_group = "programme", sharing_reason = "No consent.",
                      threshold = 5, go = 1, convention = "eta2")
    expect_true(fresh())
    expect_gt(length(extras_offered()), 0L)
    expect_false(any(grepl("Additional numbers", appendix_lines(), fixed = TRUE)))
    session$setInputs(extra = unname(extras_offered())[[1L]])
    expect_true(any(grepl("Additional numbers", appendix_lines(), fixed = TRUE)))
    # Left over from another test: not offered here, so ignored, not an error.
    session$setInputs(extra = "beta")
    expect_s3_class(appendix_lines(), "reprokit_appendix")
    expect_false(any(grepl("Additional numbers", appendix_lines(), fixed = TRUE)))
  })
})

# Typed numbers ------------------------------------------------------------------

typed_inputs <- list(
  source = "typed", typed_test = "paired", cell_n_1 = "30",
  cell_m_1 = "5.1", cell_m_2 = "4.6", cell_sd_1 = "1.2", cell_sd_2 = "1.3"
)

test_that("typed numbers are offered as a source, with the check form", {
  expect_true("typed" %in% names(txt("share", "sources")))
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "typed", typed_test = "paired")
    expect_identical(typed_code(), "paired")
    expect_true("cells" %in% names(typed_spec()))
    expect_match(as.character(output$typed_form$html), "cell_m_1", fixed = TRUE)
  })
})

test_that("typed numbers give reprokit's verdict and additions, as strings", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    do.call(session$setInputs, c(typed_inputs, list(threshold = 5, go = 1)))
    expect_true(fresh())
    s <- result()
    expect_false(inherits(s, "error"))
    expected <- reprokit::sufficient_stats(
      test = "paired", n = "30", m = c("5.1", "4.6"), sd = c("1.2", "1.3")
    )
    expect_identical(s$verdict, expected$verdict)
    v <- view()
    expect_true(v$typed)
    expect_identical(v$verdict, expected$verdict)
    expect_identical(sort(v$additions$quantity), sort(names(expected$additions)))
    expect_match(as.character(output$verdict$html), "Also publish", fixed = TRUE)
  })
})

test_that("typed numbers have no appendix and no download, and say why", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    do.call(session$setInputs, c(typed_inputs, list(threshold = 5, go = 1)))
    html <- as.character(output$appendix$html)
    expect_match(html, "needs your data or a fitted model", fixed = TRUE)
    expect_false(grepl("download", html, fixed = TRUE))
    expect_false(grepl("extra", html, fixed = TRUE))
    expect_match(as.character(output$verdict$html), "An appendix needs your data",
                 fixed = TRUE)
    # No data, so no disclosure check is claimed.
    expect_false(grepl("Passed", as.character(output$boxes$html), fixed = TRUE))
  })
})

test_that("the typed route needs numbers, and says when one is incomplete", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "typed", typed_test = "paired", go = 1)
    expect_false(fresh())
    call <- share_call()
    expect_s3_class(call, "step_error")
    expect_identical(call$step, "analysis")
    session$setInputs(cell_m_1 = "5.1", cell_m_2 = "", go = 2)
    expect_false(fresh())
  })
})

test_that("typed Student and Welch follow the version the paper names", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "typed", typed_test = "independent")
    expect_identical(typed_code(), "student")
    session$setInputs(typed_version = "welch")
    expect_identical(typed_code(), "welch")
  })
})

test_that("data and model sources still give an appendix", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = "share-04-school-anxiety",
                      test = "oneway", col_outcome = "anxiety_after",
                      col_group = "programme", threshold = 5, go = 1)
    expect_false(view()$typed)
    expect_false(grepl("needs your data or a fitted model",
                       as.character(output$appendix$html), fixed = TRUE))
  })
})

test_that("step 3 asks for nothing on the typed route, which would throw it away", {
  html <- as.character(mod_share_ui("s", practice$share))
  position <- function(pattern) regexpr(pattern, html, fixed = TRUE)[[1L]]
  panel <- function(id) {
    # The conditionalPanel that wraps an input id, and its condition.
    before <- substr(html, 1L, position(paste0('id="s-', id, '"')))
    conditions <- regmatches(before, gregexpr("data-display-if=\"[^\"]*\"", before))[[1L]]
    utils::tail(conditions, 1L)
  }
  expect_match(panel("sharing_reason"), "input.source != &#39;typed&#39;", fixed = TRUE)
  expect_match(panel("threshold"), "input.source != &#39;typed&#39;", fixed = TRUE)
  expect_match(html, "Nothing to enter here", fixed = TRUE)
})

# The appendix is checked at its printed precision (ADR 0040) ----------------------

test_that("the preview shows the check as a completed step, with reasons", {
  item <- practice$share[["share-10-mindfulness-rumination"]]
  expect_false(is.null(item))
  s <- share_verdict(share_formula("mediation", c(y = "anxiety", x = "mindfulness")),
                     list(data = item$data, test = "mediation", mediator = "rumination"))
  lines <- share_appendix(s, "No consent.", list(convention = NULL))
  expect_s3_class(lines, "reprokit_appendix")
  words <- txt("share")
  html <- as.character(appendix_check_ui(lines, words))
  expect_match(html, words$check_step_title, fixed = TRUE)
  check <- attr(lines, "check")
  expect_match(html, paste0(sum(check$status == "verified"), " verified"), fixed = TRUE)
  expect_match(html, paste0(sum(check$status == "coherent with the descriptives"),
                            " coherent with the descriptives"), fixed = TRUE)
  expect_match(html, paste0(sum(check$status == "coherent with the results"),
                            " coherent with the results"), fixed = TRUE)
  expect_match(html, "not checkable", fixed = TRUE)
  # The reason the handler declares for the bootstrap interval is shown.
  expect_match(html, check$reason[check$status == "not checkable"][[1L]], fixed = TRUE)
})

test_that("a Pearson correlation shows the verdict and advice, and no appendix", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    do.call(session$setInputs,
            c(practice_inputs(practice$share[["share-06-sleep-stress"]]), list(go = 1)))
    expect_identical(view()$verdict, "summaries_insufficient")
    expect_match(as.character(output$verdict$html), "raw data", fixed = TRUE)
    expect_match(as.character(output$appendix$html),
                 words$appendix_refused, fixed = TRUE)
    expect_no_error(output$lost)
  })
})

test_that("a failed check replaces the download with the message", {
  testServer(mod_share_server, args = list(datasets = practice$share), {
    session$setInputs(source = "demo", demo = "share-04-school-anxiety",
                      test = "oneway", col_outcome = "anxiety_after",
                      col_group = "programme", sharing_reason = "No consent.",
                      threshold = 5, go = 1, convention = "eta2")
    expect_true(fresh())
    expect_match(output$appendix_preview$html, "download", fixed = TRUE)
    failing <- function(...) {
      structure(list(numbers = data.frame(
        quantity = "p", reported = ".50", status = "inconsistent",
        checked_against = "p_from_f", stringsAsFactors = FALSE
      )), class = "reprokit_check")
    }
    # Scoped to this block: a mock that outlives it would break the other test files.
    html <- testthat::with_mocked_bindings(
      {
        session$setInputs(sharing_reason = "Changed.")
        output$appendix_preview$html
      },
      check_reported = failing,
      .package = "reprokit"
    )
    expect_match(html, "Something does not add up", fixed = TRUE)
    expect_no_match(html, "id=\"share-download\"", fixed = TRUE)
  })
})
