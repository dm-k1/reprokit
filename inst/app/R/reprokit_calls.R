# The app's calls to reprokit, in one place. Each wrapper returns a value or
# a condition object instead of throwing, so the modules can explain what
# went wrong. Results are read through reprokit_output.R. Nothing here
# computes a statistic.

# Share ------------------------------------------------------------------------

# Whether summaries suffice, from sufficient_stats(), which never errors on
# the verdict. Invalid input comes back as the error object.
share_verdict <- function(x, args = list(), threshold = 5) {
  tryCatch(
    do.call(
      reprokit::sufficient_stats,
      c(list(x), args, list(threshold = threshold))
    ),
    error = identity
  )
}

# The Markdown appendix, or the error object when it cannot be written. The
# reason is passed on as it is, empty or not (ADR 0030): without one reprokit
# warns and the appendix says none was stated. The warnings come back with the
# appendix, in attr(, "reprokit_warnings"), so the app can show them.
share_appendix <- function(stats, sharing_reason, choices = list(),
                           extra = character()) {
  choices <- Filter(\(value) !is.null(value) && nzchar(value), choices)
  caught <- character()
  out <- withCallingHandlers(
    tryCatch(
      reprokit::appendix(
        stats,
        sharing_reason = sharing_reason,
        choices = choices,
        extra = extra
      ),
      error = identity
    ),
    warning = function(w) {
      caught <<- c(caught, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (!inherits(out, "error")) attr(out, "reprokit_warnings") <- caught
  out
}

# The further numbers appendix(extra = ) can add for this result, as a named
# vector: the code appendix() takes, named by the label coverage_table() shows.
# Empty when the test offers none, or for anything that is not a result.
appendix_extra_choices <- function(stats) {
  handler <- get_field(stats, "handler", "")
  if (!(is.character(handler) && handler %in% reprokit::handlers())) {
    return(character())
  }
  rows <- reprokit::complementary_stats(handler, use = "appendix")
  stats::setNames(rows$quantity, rows$label)
}

# The appendix choices an author still has to make for a handler: the
# effect-size convention (when there is more than one), the sums of squares
# type (factorial ANOVA) and the CI level (regression and mediation).
appendix_choice_specs <- function(handler) {
  rows <- reprokit::conventions(handler)
  specs <- list()
  conventions <- rows[rows$choice == "convention", , drop = FALSE]
  if (nrow(conventions) > 1L) {
    specs$convention <- list(required = TRUE)
  }
  if (any(rows$choice == "ss_type")) {
    specs$ss_type <- list(required = FALSE)
  }
  regression <- c("lm_simple", "lm_multiple", "lm_moderation",
                  "mediation_simple")
  if (handler %in% regression) {
    specs$level <- list(required = FALSE)
  }
  specs
}

# Check ------------------------------------------------------------------------

# The complementary statistics reprokit can check for a test (a test id of
# tests.yml): quantity, label, kind, values, note. No rows without a test.
complementary_fields <- function(test) {
  if (!nzchar(test %||% "")) {
    return(data.frame(quantity = character(), label = character(),
                      kind = character(), values = character(),
                      note = character()))
  }
  fields <- reprokit::complementary_stats(test_entry(test)$handler)
  # The correlation grid takes the correlations (a simple regression's r).
  if (!is.null(test_entry(test)$check$moments)) {
    fields <- fields[fields$quantity != "r", , drop = FALSE]
  }
  fields
}

# Every quantity the form offers for a test: its APA boxes and its
# complementary ones. Nothing else is ever sent to check_reported().
offered_quantities <- function(test) {
  spec <- test_entry(test)$check
  moments <- if (!is.null(spec$moments)) c("m", "sd", "r")
  unique(c(unlist(spec$cells$quantities), unlist(spec$matrix$quantities),
           unlist(spec$terms$quantities), unlist(spec$single), moments,
           complementary_fields(test)$quantity))
}

# Runs check_reported() for a test. A two-version test (independent groups)
# is checked under both versions; `claimed` is the version the paper names,
# or "" when it does not say. Returns list(result, by_version, fits,
# claimed), or the error object.
check_numbers <- function(id, reported, args = list(), claimed = "") {
  # Only what the form offers for this test goes to reprokit, which rejects a
  # quantity that does not apply.
  reported <- reported[names(reported) %in% offered_quantities(id)]
  tests <- unlist(test_entry(id)$check$tests)
  run <- function(test) {
    # Degenerate input (n = 1 per group, df = 0) makes the statistics engine
    # warn "NaNs produced" many times; the screen already shows the outcome.
    tryCatch(
      withCallingHandlers(
        do.call(reprokit::check_reported, c(list(test), reported, args)),
        warning = function(w) {
          if (grepl("NaNs produced", conditionMessage(w), fixed = TRUE)) {
            invokeRestart("muffleWarning")
          }
        }
      ),
      error = identity
    )
  }
  by_version <- stats::setNames(lapply(tests, run), tests)
  errors <- Filter(\(x) inherits(x, "error"), by_version)
  if (length(errors) == length(by_version)) return(errors[[1L]])
  by_version <- Filter(\(x) !inherits(x, "error"), by_version)
  fits <- vapply(by_version, \(x) isTRUE(get_field(x, "consistent")),
                 logical(1))
  # `result` is read once into a view (reprokit_output.R); the raw result is
  # kept as `raw`.
  raw <- by_version[[pick_version(fits, claimed)]]
  list(
    result = check_view(raw),
    raw = raw,
    by_version = by_version,
    fits = fits,
    claimed = claimed
  )
}

# Which version's result to show: the claimed one if it fits, else the first
# that fits, else the claimed one, else the last (Welch, R's default).
pick_version <- function(fits, claimed) {
  if (nzchar(claimed) && isTRUE(fits[claimed])) return(claimed)
  if (any(fits)) return(names(fits)[fits][1L])
  if (nzchar(claimed) && claimed %in% names(fits)) return(claimed)
  names(fits)[length(fits)]
}
