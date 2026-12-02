# The app lives in inst/app (ADR 0033). Under devtools::test() and R CMD check alike,
# system.file() finds it. The app's functions are sourced into their own environment, whose
# parent is the global environment as when shiny runs the app (reprokit is not attached, so
# the app has to say reprokit::). Each test-app-*.R file calls use_app() to copy them into its
# own environment: some app helpers share a name with a reprokit internal (variant_label()), and
# the copy makes the app's version the one the tests see.
app_dir <- system.file("app", package = "reprokit")

if (nzchar(app_dir)) {
  library(shiny)
  library(bslib)
  app_env <- new.env(parent = globalenv())
  for (app_file in list.files(file.path(app_dir, "R"), full.names = TRUE)) {
    sys.source(app_file, envir = app_env)
  }
  app_env$load_app_text(file.path(app_dir, "text"))
  practice <- app_env$read_practice(file.path(app_dir, "practice"))
}

use_app <- function(env = parent.frame()) {
  list2env(as.list(app_env, all.names = TRUE), envir = env)
  invisible(env)
}
