# The app reads reprokit's results through views (R/reprokit_output.R), so a
# later reprokit that renames, drops or adds fields still draws.

use_app()

paired_data <- function(n = 12) {
  data.frame(a = datasets::sleep$extra[1:n %% 10 + 1],
             b = datasets::sleep$extra[11:20][1:n %% 10 + 1] + seq_len(n) / 10)
}

test_that("a share result with a new verdict and fields still draws", {
  formula <- share_formula("paired", c(first = "a", second = "b"))
  s <- unclass(share_verdict(formula,
                             list(data = paired_data(), test = "paired")))
  s$verdict <- "brand_new_verdict"
  s$publish <- list("n", c("M", "SD"))
  s$lost <- NULL
  s$disclosure <- NULL
  s$future_field <- data.frame(x = 1:2, y = c("a", "b"))
  v <- share_view(s)
  expect_identical(v$verdict, "brand_new_verdict")
  expect_identical(v$publish, "n, M, SD")
  expect_identical(v$lost, character())
  expect_true(v$disclosure$passed)
  expect_named(v$other, "future_field")
  words <- verdict_words(v$verdict, v$reason)
  expect_identical(words$short, "Brand new verdict")
  expect_identical(words$class, "secondary")
  html <- as.character(tagList(share_boxes(v, txt("share")),
                               share_verdict_ui(v, txt("share"))))
  expect_match(html, "Brand new verdict", fixed = TRUE)
  expect_match(html, "More from reprokit", fixed = TRUE)
  expect_match(html, "Future field", fixed = TRUE)
})

test_that("the numbers to add are listed, whatever their status", {
  s <- share_verdict(share_formula("paired", c(first = "a", second = "b")),
                     list(data = paired_data(), test = "paired"))
  v <- share_view(s)
  expect_true(appendix_possible(v$verdict))
  expect_identical(v$additions$quantity, "r")
  html <- as.character(share_additions_ui(v$additions, txt("share")))
  expect_match(html, "Also publish", fixed = TRUE)
  odd <- share_additions(list(z = list(why = "new", status = "someday")))
  expect_identical(odd$status, "someday")
  expect_match(as.character(share_additions_ui(odd, txt("share"))), "Someday")
})

test_that("a check result with missing columns and a new status still draws", {
  x <- unclass(reprokit::check_reported("student", n = c("12", "12"),
                                        m = c("5.1", "4.6"),
                                        sd = c("1.2", "1.3"), t = "0.98",
                                        df = "22", p = ".34"))
  x$numbers$checked_against <- NULL
  x$numbers$status[1L] <- "newly_invented"
  x$missing <- NULL
  x$level <- 7L
  x$future_field <- "hello"
  v <- check_view(x)
  expect_true(all(c("quantity", "reported", "status", "checked_against") %in%
                    names(v$numbers)))
  expect_identical(nrow(v$missing), 0L)
  expect_named(v$other, "future_field")
  expect_identical(level_words(7L), "Level 7")
  counts <- status_counts(v$numbers)
  expect_lt(counts$checked, counts$total)
  r <- list(result = v, fits = c(student = TRUE), claimed = "")
  html <- as.character(tagList(check_boxes(r), check_numbers_table(v$numbers),
                               check_level_ui(v), other_fields_ui(v$other)))
  expect_match(html, "newly_invented", fixed = TRUE)
  expect_match(html, "Future field", fixed = TRUE)
})

test_that("Help lists every verdict reprokit can give", {
  catalogue <- verdict_catalogue()
  expect_identical(names(catalogue), as.character(reprokit::verdicts()))
  html <- as.character(help_results(txt("help")))
  for (v in catalogue) expect_match(html, v$title, fixed = TRUE)
})

test_that("before a run only the inputs show; results come after", {
  uis <- list(mod_check_ui("check"), mod_share_ui("share", practice$share))
  for (ui in uis) {
    html <- as.character(ui)
    expect_match(html, "class=\"tool is-setup", fixed = TRUE)
    expect_match(html, "tool-inputs", fixed = TRUE)
    expect_match(html, "tool-results", fixed = TRUE)
    expect_false(grepl("bslib-sidebar-layout", html, fixed = TRUE))
  }
  check <- as.character(mod_check_ui("check"))
  # The numbers are typed in the input panel, not in a results tab.
  expect_match(check, "Type the numbers", fixed = TRUE)
  expect_false(grepl("<a[^>]*data-value=\"numbers\"", check))
  # The result boxes come after the result tabs.
  expect_lt(regexpr("check-tabs", check), regexpr("check-boxes", check))
})

test_that("the tools switch to the results once there is one, and back", {
  testServer(mod_check_server, {
    session$setInputs(test = "paired", claim_tail = "", num_n = "20",
                      cell_m_1 = "5.1", cell_m_2 = "4.6", cell_sd_1 = "1.2",
                      cell_sd_2 = "1.1", num_t = "2.85", num_df = "19",
                      num_p = ".010", arg_mu = 0)
    expect_false(fresh())
    session$setInputs(go = 1)
    expect_true(fresh())
    session$setInputs(clear = 1)
    expect_false(fresh())
  })
})

test_that("dark is the default colour scheme", {
  js <- paste(readLines(file.path(app_dir, "www", "app.js")), collapse = "\n")
  expect_match(js, "stored() === \"light\" ? \"light\" : \"dark\"",
               fixed = TRUE)
})

test_that("other numbers can be typed from reprokit's list of names", {
  spec <- test_entry("pearson")$check
  shape <- form_shape(spec, list(), NULL)
  html <- as.character(other_block(NS("x"), spec, \(id, from_fill) ""))
  expect_match(html, "Other numbers", fixed = TRUE)
  expect_false(grepl("value=\"r\"", html, fixed = TRUE))
  input <- list(num_n = "30", num_r = ".41", other_pearson_q_1 = "r2",
                other_pearson_v_1 = ".17")
  got <- collect_form(input, spec, shape, "pearson")
  expect_identical(got$reported$r2, ".17")
  # Another test has its own rows.
  expect_null(collect_form(input, spec, shape, "paired")$reported$r2)
  input$other_pearson_q_2 <- "r2"
  input$other_pearson_v_2 <- ".18"
  expect_match(collect_form(input, spec, shape, "pearson")$problem, "already")
})

test_that("night shift is a paired test, and every answer is short", {
  item <- practice$share[["share-03-night-shift"]]
  expect_identical(item$analysis$test, "paired")
  for (item in c(practice$check, practice$share)) {
    words <- length(strsplit(trimws(item$answer), "\\s+")[[1L]])
    expect_lt(words, 70, label = item$id)
  }
})

test_that("outputs are set to render while hidden only after they exist", {
  # outputOptions() fails in a real session (not in testServer) when the
  # output is defined later in the server function.
  for (file in c("mod_check.R", "mod_share.R")) {
    lines <- readLines(file.path(app_dir, "R", file))
    defined <- grep("^\\s*output\\$[a-z_]+ <-", lines)
    options <- grep("outputOptions\\(", lines)
    expect_gt(min(options), max(defined), label = file)
  }
})

test_that("a disclosure without `passed` fails when it has problems", {
  item <- practice$share[["share-03-night-shift"]]
  a <- item$analysis
  s <- share_verdict(share_formula(a$test, unlist(a$columns)),
                     list(data = item$data, test = a$version))
  v <- share_view(s)
  expect_false(v$disclosure$passed)
  html <- as.character(share_boxes(v, txt("share")))
  expect_match(html, "Flagged", fixed = TRUE)
  expect_match(html, "The raw data", fixed = TRUE)
})

test_that("errors are headed by what kind of error they are", {
  bad <- tryCatch(reprokit::check_reported("pearson", n = "abc", r = ".41"),
                  error = identity)
  expect_match(as.character(error_box(bad)), "Check your input.", fixed = TRUE)
  other <- simpleError("boom")
  expect_match(as.character(error_box(other)), "Something went wrong.",
               fixed = TRUE)
  expect_false(grepl("could not do this yet", as.character(error_box(bad))))
})
