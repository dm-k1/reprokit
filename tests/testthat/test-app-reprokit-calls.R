# The app reaches reprokit only through its exported functions (ADR 0033). The boundary used to
# be a repository; now these tests are the boundary.

app_r_files <- function() {
  c(list.files(file.path(app_dir, "R"), pattern = "\\.[Rr]$", full.names = TRUE),
    file.path(app_dir, "app.R"))
}

parse_tokens <- function(file) {
  utils::getParseData(parse(file, keep.source = TRUE), includeText = TRUE)
}

# Calls such as pkg::name, as c(pkg, name) pairs, plus every `:::`.
namespace_uses <- function(file) {
  tokens <- parse_tokens(file)
  tokens <- tokens[tokens$terminal, ]
  tokens <- tokens[order(tokens$line1, tokens$col1), ]
  at <- which(tokens$token %in% c("NS_GET", "NS_GET_INT"))
  data.frame(
    file = rep(basename(file), length(at)),
    line = tokens$line1[at],
    op = tokens$text[at],
    pkg = tokens$text[at - 1L],
    name = gsub("[`\"']", "", tokens$text[at + 1L]),
    stringsAsFactors = FALSE
  )
}

test_that("nothing in the app uses ::: or getFromNamespace()", {
  files <- app_r_files()
  expect_true(length(files) > 1L)
  hits <- character()
  for (file in files) {
    uses <- namespace_uses(file)
    internal <- uses[uses$op == ":::", ]
    if (nrow(internal) > 0L) {
      hits <- c(hits, paste0(basename(file), ":", internal$line, ": ", internal$pkg, ":::",
                             internal$name))
    }
    tokens <- parse_tokens(file)
    tokens <- tokens[tokens$terminal, ]
    bad <- tokens[tokens$text %in% c("getFromNamespace", "get", "getAnywhere", "asNamespace",
                                      "loadNamespace") &
                    tokens$token %in% c("SYMBOL_FUNCTION_CALL", "SYMBOL", "STR_CONST"), ]
    if (nrow(bad) > 0L) {
      hits <- c(hits, paste0(basename(file), ":", bad$line1, ": ", bad$text, "()"))
    }
  }
  expect(length(hits) == 0L,
         paste(c("The app reaches into package internals:", hits), collapse = "\n"))
})

test_that("every reprokit:: call in the app names an exported function", {
  uses <- do.call(rbind, lapply(app_r_files(), namespace_uses))
  ours <- uses[uses$pkg == "reprokit", ]
  expect_true(nrow(ours) > 0L, info = "the scan found no reprokit:: calls, so it is not scanning")
  missing <- ours[!(ours$name %in% getNamespaceExports("reprokit")), ]
  expect(nrow(missing) == 0L,
         paste(c("reprokit:: names that are not exported:",
                 paste0(missing$file, ":", missing$line, ": ", missing$name)), collapse = "\n"))
})

test_that("the packages the app calls with :: are declared in Imports", {
  uses <- do.call(rbind, lapply(app_r_files(), namespace_uses))
  desc <- system.file("DESCRIPTION", package = "reprokit")
  skip_if(desc == "", "package not installed")
  imports <- read.dcf(desc, fields = "Imports")[1, 1]
  declared <- trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]]))
  base_pkgs <- c("base", "stats", "utils", "methods", "tools", "datasets", "graphics")
  expect_true(all(uses$pkg %in% c(declared, base_pkgs, "reprokit")),
              info = paste("used:", paste(sort(unique(uses$pkg)), collapse = ", ")))
})

test_that("the boundary scan itself bites", {
  skip_if_not_installed("withr")
  file <- withr::local_tempfile(fileext = ".R")
  writeLines(c("x <- reprokit:::abort_input", "y <- reprokit::appendix"), file)
  uses <- namespace_uses(file)
  expect_identical(uses$op, c(":::", "::"))
  expect_identical(uses$name, c("abort_input", "appendix"))
})
