# ADR 0002: the package stays dependency-light; heavy packages (lme4, lavaan, ...) go in Suggests.
# ADR 0033 (as decided by the user): the app's packages are Imports, so one install runs
# the app. Nothing else may be added to Imports.
app_packages <- c("shiny", "bslib", "commonmark", "fontawesome", "yaml", "htmltools")

test_that("Imports are base R plus exactly the app's packages", {
  desc <- system.file("DESCRIPTION", package = "reprokit")
  skip_if(desc == "", "package not installed")
  imports <- read.dcf(desc, fields = "Imports")[1, 1]
  pkgs <- if (is.na(imports)) character() else trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]]))
  expect_setequal(pkgs, c("stats", "utils", app_packages))
})

test_that("the statistics code in R/ uses only base R packages through ::", {
  # Under covr or R CMD check the tests can run next to the installed package, whose R/ holds
  # only the lazy-load database. No .R files there means no sources to scan, not a pass.
  r_dir <- testthat::test_path("..", "..", "R")
  sources <- list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE)
  # Only the launcher file may touch the app's packages (ADR 0033).
  sources <- sources[basename(sources) != "run_app.R"]
  skip_if(length(sources) == 0L, "package sources not available")
  used <- unlist(lapply(sources, function(path) {
    parsed <- utils::getParseData(parse(path, keep.source = TRUE))
    parsed$text[parsed$token == "SYMBOL_PACKAGE"]
  }))
  expect_true(length(used) > 0L, info = "the scan found no pkg:: calls, so it is not scanning")
  expect_true(all(used %in% c("stats", "utils", "methods")),
              info = paste("used:", paste(sort(unique(used)), collapse = ", ")))
})
