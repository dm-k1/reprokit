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
# vector: the label coverage_table() shows (its `extras` column) names each
# code. reprokit exports the labels but not the codes; the codes come from
# the error appendix() gives for a name the test does not offer, which lists
# the valid ones. Empty when the test offers none.
appendix_extra_choices <- function(stats) {
  probe <- "<none>"
  said <- tryCatch(
    {
      suppressWarnings(reprokit::appendix(stats, extra = probe))
      ""
    },
    error = conditionMessage
  )
  said <- sub("^.*Valid extras:", "", said)
  codes <- regmatches(said, gregexpr("`[^`]+`", said))[[1L]]
  codes <- setdiff(gsub("`", "", codes, fixed = TRUE), probe)
  if (length(codes) == 0L) return(character())
  labels <- extra_labels(get_field(stats, "handler", ""))
  if (length(labels) != length(codes)) labels <- codes
  stats::setNames(codes, labels)
}

# The labels in the coverage table's `extras` cell for a handler, in the order
# reprokit lists the extras. Found through the test that uses the handler.
extra_labels <- function(handler) {
  ids <- names(app_store$tests)
  id <- ids[vapply(ids, \(x) identical(test_entry(x)$handler, handler),
                   logical(1))]
  if (length(id) == 0L) return(character())
  row <- coverage_row(id[[1L]])
  if (is.null(row)) return(character())
  strsplit(row$extras[[1L]], ", ", fixed = TRUE)[[1L]]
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

# Runs check_reported() for a test. A two-version test (independent groups)
# is checked under both versions; `claimed` is the version the paper names,
# or "" when it does not say. Returns list(result, by_version, fits,
# claimed), or the error object.
check_numbers <- function(id, reported, args = list(), claimed = "") {
  tests <- unlist(test_entry(id)$check$tests)
  run <- function(test) {
    tryCatch(
      do.call(reprokit::check_reported, c(list(test), reported, args)),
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
