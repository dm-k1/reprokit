# Practice examples (inst/app/practice/).

use_app()

test_that("there are eleven papers and twelve datasets, the APA table first", {
  expect_length(practice$check, 11L)
  expect_identical(names(practice$check)[[1L]], "check-00-apa-sample-table")
  expect_length(practice$share, 12L)
})

test_that("every check example gets the result its answer describes", {
  for (item in practice$check) {
    x <- item$check
    expect_true(x$test %in% test_ids("check"), info = item$id)
    out <- check_numbers(x$test, parse_reported(x$reported),
                         x$args %||% list())
    expect_identical(out$result$checked, item$expected$checked,
                     info = item$id)
    if (out$result$checked) {
      expect_identical(out$result$consistent, item$expected$consistent,
                       info = item$id)
    }
  }
})

test_that("the APA table card is what check_reported() returns for its numbers", {
  item <- practice$check[["check-00-apa-sample-table"]]
  expect_match(item$source, "Table 7.8", fixed = TRUE)
  x <- item$check
  args <- c(list(n = c("24", "18"), m = c("759", "694"), sd = c("87", "42"),
                 t = "2.877", df = "40", p = ".006", d = "0.840"))
  expect_identical(x$reported, args)
  student <- do.call(reprokit::check_reported, c(list("student"), args))
  welch <- do.call(reprokit::check_reported, c(list("welch"), args))
  expect_true(student$consistent)
  expect_false(welch$consistent)
  expect_identical(student$numbers$status[student$numbers$quantity == "d"],
                   "not reproducible")
  expect_false(any(student$numbers$status == "inconsistent"))
  # The app shows the version that fits.
  expect_identical(item$expected$consistent, student$consistent)
})

test_that("the cards never name the kind of example they are", {
  revealing <- "consistent|inconsistent|suffice|no summary suffices|fabricat"
  for (item in c(practice$check, practice$share)) {
    shown <- paste(item$title, item$story, item$question, item$as_printed,
                   item$plan)
    expect_false(grepl(revealing, shown, ignore.case = TRUE), info = item$id)
  }
})

test_that("each example is one card in the agreed order, without a button", {
  for (item in c(practice$check, practice$share)) {
    html <- as.character(example_card(item, txt("practice"), NS("p")))
    expect_identical(lengths(regmatches(html, gregexpr("class=\"card ", html))),
                     1L, info = item$id)
    expect_false(grepl("p-send", html, fixed = TRUE), info = item$id)
    # The field heads the card; the title opens its body.
    header <- regexpr("card-header", html)
    title <- regexpr(item$title, html, fixed = TRUE)
    expect_lt(header, title)
    parts <- c(item$title, if (item$type == "check") "As printed in the paper",
               if (!is.null(item$scenario_reason) || item$type == "share") {
                 item$reason_label %||% "Their reason"
               },
               "Your task",
               "Answer and discussion")
    at <- vapply(parts, \(x) regexpr(x, html, fixed = TRUE)[[1L]], 1)
    expect_true(all(at > 0L), info = item$id)
    expect_false(is.unsorted(at), info = item$id)
  }
})

test_that("the page is one screen: two tools and a help tab", {
  html <- as.character(app_ui(practice))
  for (tab in c("check", "share", "help")) {
    expect_match(html, paste0("data-value=\"", tab, "\""))
  }
  for (label in c("Check Paper", "Publish data", "Help")) {
    expect_match(html, label, fixed = TRUE)
  }
  expect_false(grepl("navbar|offcanvas", html))
})

test_that("help sub-tabs come in the agreed order", {
  words <- txt("help", "tabs")
  expect_identical(
    names(words),
    c("how", "practice", "results", "words", "coverage", "apa", "data")
  )
  expect_identical(words$data, "Data safety")
  html <- as.character(help_tab(practice))
  find <- \(w) regexpr(w, html, fixed = TRUE)[[1]]
  positions <- vapply(unlist(words), find, 1)
  expect_true(all(positions > 0))
  expect_false(is.unsorted(positions))
  expect_match(html, "For readers who want to check", fixed = TRUE)
})

test_that("no drag handles; Publish data runs with Does APA suffice?", {
  html <- as.character(app_ui(practice))
  expect_false(grepl("drag-handle", html, fixed = TRUE))
  expect_match(html, "Does APA suffice?", fixed = TRUE)
  expect_false(grepl("Consult the oracle", html, fixed = TRUE))
})

# Whether every sidebar is fixed open. Older bslib leaves the fold button
# out; newer bslib always writes it and hides it for fixed sidebars, which it
# marks with data-collapsible-desktop="false".
sidebars_fixed <- function(html) {
  !grepl("collapse-toggle", html, fixed = TRUE) ||
    !grepl("data-collapsible-desktop=\"true\"", html, fixed = TRUE)
}

test_that("sidebars have no collapse toggle and step 3 help is a fold-out", {
  html <- as.character(app_ui(practice))
  expect_true(sidebars_fixed(html))
  expect_match(html, "<details class=\"fold\">", fixed = TRUE)
})

test_that("result boxes show a title line, then the value and its hint", {
  box <- as.character(result_box("Verdict", "Consistent", "All fine", "check"))
  expect_match(box, "class=\"oracle-box")
  for (part in c("box-title", "box-line", "box-value", "box-hint")) {
    expect_match(box, part)
  }
  expect_false(grepl("bslib-value-box", box, fixed = TRUE))
})

test_that("sidebars cannot be resized or folded away", {
  html <- as.character(app_ui(practice))
  expect_false(grepl("data-resizable", html, fixed = TRUE))
  expect_true(sidebars_fixed(html))
})

test_that("the title bar has a dark mode switch", {
  html <- as.character(title_bar())
  expect_match(html, "id=\"theme_toggle\"", fixed = TRUE)
  expect_match(html, "Dark mode", fixed = TRUE)
  expect_match(html, "Light mode", fixed = TRUE)
  css <- readLines(file.path(app_dir, "www", "app.css"))
  expect_true(any(grepl("[data-bs-theme=\"dark\"]", css, fixed = TRUE)))
})

test_that("unconfirmed is neutral grey, not the green-tinted slate", {
  expect_identical(txt("statuses", "unconfirmed", "class"), "secondary")
  colours <- bslib::bs_get_variables(app_theme(), "secondary")
  expect_identical(tolower(unname(colours)), "#6c757d")
})

test_that("the data sources are plain nouns, practice dataset last", {
  sources <- txt("share", "sources")
  expect_identical(names(sources), c("csv", "rds", "typed", "demo"))
  expect_false(any(grepl("^(A|An) ", unlist(sources))))
})

test_that("the whole app starts without errors", {
  testServer(app_server(practice), {
    session$setInputs(`practice-kind` = "share",
                      `practice-pick_share` = "share-02-face-memory")
    expect_true(TRUE)
  })
})

test_that("every card keeps the authors' reason in its scenario, under scenario_reason", {
  for (item in c(practice$check, practice$share)) {
    # The published APA table has no story about a reason; it has none to show.
    if (item$id != "check-00-apa-sample-table") {
      expect_true(nzchar(item$scenario_reason), info = item$id)
    }
    expect_null(item$sharing_reason, info = item$id)
    # A card whose authors do share (a `plan`) shows the plan instead of a reason.
    if (is.null(item$plan) && !is.null(item$scenario_reason)) {
      expect_match(as.character(example_card(item, txt("practice"), NS("p"))),
                   substr(trimws(item$scenario_reason), 1, 20), fixed = TRUE, info = item$id)
    }
  }
})

test_that("the reason guide is in the practice cards, not in the Publish data form", {
  guide <- txt("practice")$reason_guide_title
  for (item in c(practice$check, practice$share)) {
    html <- as.character(example_card(item, txt("practice"), NS("p")))
    expect_identical(grepl(guide, html, fixed = TRUE),
                     is.null(item$plan) && !is.null(item$scenario_reason),
                     info = item$id)
  }
  form <- as.character(mod_share_ui("s", practice$share))
  expect_match(form, "sharing_reason", fixed = TRUE)
  expect_false(grepl(guide, form, fixed = TRUE))
  expect_false(grepl("Usually good|second look|placeholder", form))
  expect_null(txt("share")$reason_placeholder)
  expect_null(txt("share")$reason_help)
  expect_match(form, txt("share")$reason_optional, fixed = FALSE)
})
