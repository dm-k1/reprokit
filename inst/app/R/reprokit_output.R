# Reading what reprokit returns. reprokit is experimental: its fields, names
# and verdicts may change between versions. Every result is read here, into a
# "view" with a fixed shape that the rest of the app relies on:
#
# * a missing field gets an empty default, so the app still draws;
# * a field of a different shape is coerced (a list becomes text, a matrix a
#   data frame, a missing column is added as NA);
# * a verdict, status or quantity the app has no words for is shown with
#   reprokit's own name (and reason, where reprokit gives one), in neutral
#   colours;
# * any field the app does not know is kept in `other`, and shown in a
#   "More from reprokit" fold-out, so new output is never lost.
#
# Only the names of fields are known here; no number is computed.

# Generic readers --------------------------------------------------------------

# A field of a result, or `default` when it is missing or NULL.
get_field <- function(x, name, default = NULL) {
  value <- tryCatch(x[[name]], error = \(e) NULL)
  if (is.null(value)) default else value
}

# Any value as one line of text.
as_text <- function(x, sep = "; ") {
  if (is.null(x) || length(x) == 0L) return("")
  if (is.list(x)) x <- vapply(x, as_text, character(1), sep = ", ")
  x <- as.character(x)
  paste(x[!is.na(x) & nzchar(x)], collapse = sep)
}

# Any value as a character vector (one entry per element).
as_lines <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character())
  if (is.list(x)) {
    return(unlist(lapply(x, as_text, sep = ", "), use.names = FALSE))
  }
  x <- as.character(x)
  x[!is.na(x) & nzchar(x)]
}

# Any value as a data frame with at least the given columns (missing ones are
# NA). List columns are kept; a matrix or a list of rows is converted.
as_frame <- function(x, columns = character()) {
  frame <- tryCatch(
    {
      if (is.null(x)) {
        data.frame()
      } else if (is.data.frame(x)) {
        x
      } else if (is.matrix(x)) {
        as.data.frame(x, stringsAsFactors = FALSE)
      } else if (is_list_of_rows(x)) {
        rows <- lapply(x, function(row) {
          row <- lapply(row, \(v) if (length(v) == 1L) v else list(v))
          as.data.frame(row, stringsAsFactors = FALSE)
        })
        do.call(rbind_fill, rows)
      } else {
        as.data.frame(x, stringsAsFactors = FALSE)
      }
    },
    error = \(e) data.frame()
  )
  for (column in setdiff(columns, names(frame))) {
    frame[[column]] <- rep(NA, nrow(frame))
  }
  frame
}

# Whether `x` is a non-empty list whose elements are all lists (rows).
is_list_of_rows <- function(x) {
  is.list(x) && length(x) > 0L && all(vapply(x, is.list, logical(1)))
}

# rbind for data frames whose columns differ.
rbind_fill <- function(...) {
  frames <- list(...)
  columns <- unique(unlist(lapply(frames, names)))
  frames <- lapply(frames, function(f) {
    for (column in setdiff(columns, names(f))) f[[column]] <- NA
    f[columns]
  })
  do.call(rbind, frames)
}

# The fields of `x` the app does not know, as a named list.
other_fields <- function(x, known) {
  if (!is.list(x)) return(list())
  names <- setdiff(names(x), known)
  x[names]
}

# A code such as "apa_plus_suffices" in words: "Apa plus suffices".
code_words <- function(code) {
  words <- gsub("[_.]+", " ", as.character(code))
  paste0(toupper(substring(words, 1, 1)), substring(words, 2))
}

# Share: sufficient_stats() ----------------------------------------------------

share_known <- c("handler", "verdict", "verdict_reason", "publish", "meta",
                 "disclosure", "choices_read", "additions", "lost", "stats")

share_view <- function(s) {
  disclosure <- get_field(s, "disclosure", list())
  problems <- unique(as_lines(get_field(disclosure, "problems")))
  # reprokit may leave `passed` out when the check fails; then the problems
  # decide.
  passed <- get_field(disclosure, "passed")
  passed <- if (is.logical(passed) && length(passed) == 1L && !is.na(passed)) {
    passed
  } else {
    length(problems) == 0L
  }
  list(
    handler = as_text(get_field(s, "handler", "")),
    verdict = as_text(get_field(s, "verdict", "")),
    reason = as_text(get_field(s, "verdict_reason", ""), sep = " "),
    publish = as_text(get_field(s, "publish", ""), sep = ", "),
    additions = share_additions(get_field(s, "additions", list())),
    lost = as_lines(get_field(s, "lost")),
    disclosure = list(
      passed = passed,
      checked = as_lines(get_field(disclosure, "checked")),
      problems = problems,
      threshold = get_field(disclosure, "threshold", NA)
    ),
    choices_read = get_field(s, "choices_read", list()),
    # Typed numbers: no data, so no disclosure check and no appendix.
    typed = identical(get_field(get_field(s, "meta", list()), "route"), "typed"),
    other = other_fields(s, share_known)
  )
}

# The numbers to publish beyond the APA set, one row each: quantity, why,
# status (present, missing, implied, or anything newer) and the implied
# range as text.
share_additions <- function(additions) {
  rows <- lapply(names(additions) %||% seq_along(additions), function(name) {
    a <- additions[[name]]
    range <- get_field(a, "range")
    data.frame(
      quantity = as_text(get_field(a, "quantity", name)),
      why = as_text(get_field(a, "why", ""), sep = " "),
      status = as_text(get_field(a, "status", "")),
      range = if (length(range) == 2L && is.numeric(range)) {
        paste(show_number(range[[1L]]), "to", show_number(range[[2L]]))
      } else {
        as_text(range, sep = " to ")
      },
      stringsAsFactors = FALSE
    )
  })
  if (length(rows) == 0L) {
    return(as_frame(NULL, c("quantity", "why", "status", "range")))
  }
  do.call(rbind_fill, rows)
}

# The words and colour for a verdict: the app's own when it knows the verdict,
# otherwise reprokit's name with a neutral colour and reprokit's reason.
verdict_words <- function(verdict, reason = "") {
  known <- app_store$text$verdicts[[verdict]]
  if (!is.null(known)) return(known)
  list(
    icon = "circle-info",
    short = code_words(verdict),
    title = code_words(verdict),
    class = "secondary",
    meaning = if (nzchar(reason)) reason else txt("app", "unknown_verdict"),
    appendix = TRUE
  )
}

# Whether an appendix can be written for this verdict. The app's words say so
# for the verdicts it knows; for a new one, reprokit is asked and its refusal,
# if any, is shown.
appendix_possible <- function(verdict) {
  !isFALSE(verdict_words(verdict)$appendix)
}

# The verdicts reprokit can give, in its own order, with the app's words.
verdict_catalogue <- function() {
  names <- tryCatch(as.character(reprokit::verdicts()),
                    error = \(e) names(app_store$text$verdicts))
  stats::setNames(lapply(names, verdict_words), names)
}

# Check: check_reported() ------------------------------------------------------

check_known <- c("handler", "numbers", "level", "missing", "variants",
                 "relations", "implied", "implied_inputs", "checked", "notes",
                 "consistent", "ceiling", "ceiling_level")

# The columns of the two checks of each number, per check: the outcome, the relations it was
# checked against and the range they give.
check_columns <- c("descriptives", "descriptives_against", "descriptives_range",
                   "results", "results_against", "results_range")

check_view <- function(x) {
  numbers <- as_frame(get_field(x, "numbers"), c("quantity", "reported", "status",
                                                   "checked_against", check_columns))
  numbers$reported <- vapply(numbers$reported, as_text, character(1),
                             sep = ", ")
  numbers$status <- as.character(numbers$status)
  # The text columns: the two checks (outcome, relations used, derived range) are
  # empty when reprokit has nothing to say, or is older than the two checks.
  for (column in c("checked_against", check_columns)) {
    numbers[[column]] <- vapply(numbers[[column]], as_text, character(1))
  }
  missing <- as_frame(get_field(x, "missing"),
                      c("quantity", "would_reach_level", "implied_range",
                        "together"))
  variants <- get_field(x, "variants", list())
  variants <- lapply(variants, as_frame, columns = c("variant", "fits"))
  level <- suppressWarnings(as.integer(get_field(x, "level", 0L))[1L])
  list(
    handler = as_text(get_field(x, "handler", "")),
    numbers = numbers,
    level = if (is.na(level)) 0L else level,
    ceiling = as_text(get_field(x, "ceiling", "")),
    missing = missing,
    variants = variants,
    implied = range_list(get_field(x, "implied", list())),
    implied_inputs = get_field(x, "implied_inputs", list()),
    checked = isTRUE(get_field(x, "checked", FALSE)),
    consistent = isTRUE(get_field(x, "consistent", FALSE)),
    notes = as_lines(get_field(x, "notes")),
    other = other_fields(x, check_known)
  )
}

# Implied ranges as list(quantity = list(lower, upper)), from either that
# shape or a plain c(lower, upper).
range_list <- function(implied) {
  out <- lapply(implied, function(r) {
    if (is.list(r)) {
      list(lower = get_field(r, "lower", NA), upper = get_field(r, "upper", NA))
    } else if (length(r) >= 2L) {
      list(lower = r[[1L]], upper = r[[2L]])
    } else {
      NULL
    }
  })
  Filter(Negate(is.null), out)
}

# The words for a number's status, with a neutral fallback for a new one.
status_words <- function(status) {
  app_store$text$statuses[[status]] %||%
    list(label = code_words(status), class = "secondary", checked = FALSE,
         meaning = txt("app", "unknown_status"))
}

# Counts of the statuses, for the result box. Which statuses count as
# "checked" comes from the app's words (statuses.<name>.checked).
status_counts <- function(numbers) {
  status <- as.character(numbers$status)
  checked <- vapply(status, \(s) isTRUE(status_words(s)$checked), logical(1))
  list(
    total = length(status),
    checked = sum(checked),
    inconsistent = sum(status == "inconsistent"),
    unconfirmed = sum(status == "unconfirmed")
  )
}

# The words for a coverage level, with a fallback beyond the known ones.
level_words <- function(level) {
  levels <- unlist(txt("levels"))
  if (level >= 0L && level < length(levels)) return(levels[[level + 1L]])
  fill_in(txt("app", "unknown_level"), level = level)
}

# Showing what the app does not know -----------------------------------------

# A fold-out with the fields of a result the app has no place for yet.
other_fields_ui <- function(other) {
  other <- Filter(\(v) length(v) > 0L, other)
  if (length(other) == 0L) return(NULL)
  tags$details(
    class = "fold",
    tags$summary(txt("app", "more_from_reprokit")),
    tags$dl(lapply(names(other), function(name) {
      tagList(tags$dt(code_words(name)),
              tags$dd(generic_value_ui(other[[name]])))
    }))
  )
}

# Any value, drawn plainly: a table for a data frame, a list for a list, text
# otherwise. Nested lists are drawn two levels deep.
generic_value_ui <- function(value, depth = 0L) {
  if (is.data.frame(value) || is.matrix(value)) {
    frame <- as.data.frame(value, stringsAsFactors = FALSE)
    return(div(
      class = "table-responsive",
      tags$table(
        class = "table table-sm",
        tags$thead(tags$tr(lapply(names(frame), tags$th))),
        tags$tbody(lapply(seq_len(nrow(frame)), function(i) {
          tags$tr(lapply(frame[i, , drop = FALSE],
                         \(cell) tags$td(as_text(cell, sep = ", "))))
        }))
      )
    ))
  }
  if (is.list(value) && depth < 2L) {
    labels <- names(value) %||% rep("", length(value))
    return(tags$ul(lapply(seq_along(value), function(i) {
      tags$li(if (nzchar(labels[[i]])) tags$b(paste0(code_words(labels[[i]]),
                                                     ": ")),
              generic_value_ui(value[[i]], depth + 1L))
    })))
  }
  tags$span(as_text(value, sep = ", "))
}
