# Small UI building blocks shared by the tabs. Layout only, no statistics.
# Icons come from Font Awesome (shiny::icon()); the app uses no emoji.

`%||%` <- function(x, default) if (is.null(x)) default else x

# Theme ------------------------------------------------------------------------
# The Open Science Framework's palette (from OSF's own stylesheets): a navy
# title bar, OSF blue, teal and slate. Results use blue for "fits", red for
# "does not fit" and orange for remarks: blue against red and orange stays
# distinguishable with the common forms of colour blindness, and no result
# relies on colour alone (each also has an icon and a word).
app_theme <- function() {
  bs_theme(
    version = 5,
    primary = "#337ab7",
    secondary = "#6c757d",
    success = "#2d6a9f",
    info = "#80c2f7",
    warning = "#f0ad4e",
    danger = "#b52b27",
    light = "#ecf0f1",
    dark = "#263947",
    fg = "#333333",
    bg = "#ffffff",
    base_font = font_collection(
      "Open Sans", "Helvetica Neue", "Helvetica", "Arial", "sans-serif"
    ),
    "border-radius" = ".35rem"
  )
}

# The stylesheet lives in www/app.css.
app_css <- function() {
  tagList(
    tags$link(rel = "stylesheet", type = "text/css", href = "app.css"),
    tags$script(src = "app.js")
  )
}

# Explanations -----------------------------------------------------------------

# A round "?" that opens an explanation when clicked (works on touch screens).
help_icon <- function(text, title = NULL) {
  popover(
    tags$span(
      class = "help-icon", role = "button", tabindex = "0",
      `aria-label` = "More information", "?"
    ),
    text,
    title = title
  )
}

label_with_help <- function(label, text) {
  tags$span(label, " ", help_icon(text, title = label))
}

# A soft box with an explanation, always visible.
explain <- function(..., title = NULL, icon_name = "lightbulb") {
  div(
    class = "explain-box",
    if (!is.null(title)) {
      div(class = "explain-title", icon(icon_name), " ", title)
    },
    ...
  )
}

# The title of a numbered step in a sidebar accordion.
step_title <- function(number, title) {
  tags$span(
    class = "step-title",
    tags$span(class = "step-number", number),
    title
  )
}

# Results ----------------------------------------------------------------------

status_badge <- function(status) {
  info <- status_words(status)
  tags$span(
    class = paste0("badge status-badge text-bg-", info$class %||% "secondary"),
    if (!is.null(info$icon)) icon(info$icon), " ", status
  )
}

# The words, icon and colour of one check's outcome ("holds", "fails", ...); an empty or
# unknown outcome reads "not checked".
outcome_words <- function(outcome) {
  known <- app_store$text$check$outcomes
  if (is.na(outcome) || !nzchar(outcome)) return(known$none)
  known[[outcome]] %||% list(label = code_words(outcome), icon = "minus", class = "secondary")
}

# One check of one number: a badge with the outcome and the reason in words, with the range
# the other numbers give when it fails.
check_cell <- function(outcome, against, range) {
  info <- outcome_words(outcome)
  reason <- check_reason(outcome, against, range)
  tagList(
    tags$span(class = paste0("badge status-badge text-bg-", info$class),
              icon(info$icon), " ", info$label),
    if (nzchar(reason)) tags$div(class = "check-reason", tags$small(reason))
  )
}

# "p from t and df, with t from n, M and SD" and, for a failure, "gives 0.80 to 0.84".
check_reason <- function(outcome, against, range) {
  if (is.na(against) || !nzchar(against)) return("")
  words <- if (identical(outcome, "not reproducible")) {
    # "no convention tried reproduces it (d_from_t; d_from_descriptives)"
    parts <- regmatches(against, regexec("^(.*) \\((.*)\\)$", against))[[1L]]
    if (length(parts) == 3L) {
      paste0(parts[[2L]], " (", checked_with_words(parts[[3L]]), ")")
    } else {
      against
    }
  } else {
    checked_with_words(against)
  }
  if (identical(outcome, "fails") && !is.na(range) && nzchar(range)) {
    words <- paste(words, txt("check", "gives"), range)
  }
  words
}

# The 0-3 coverage ladder with the current level highlighted.
# A numbered list of steps with the one reached highlighted. `current` is its
# position (NA: none). With `cumulative`, the steps below it are marked done too,
# as for coverage levels, where reaching a level means passing those below.
ladder <- function(steps, current, cumulative = TRUE, first = 1L) {
  tags$ol(
    class = "level-ladder",
    lapply(seq_along(steps), function(i) {
      state <- if (isTRUE(i == current)) {
        "current"
      } else if (cumulative && isTRUE(i < current)) {
        "done"
      }
      tags$li(
        class = paste("level-step", state),
        tags$span(class = "level-number", i - 1L + first),
        tags$span(steps[[i]])
      )
    })
  )
}

# Coverage levels 0 to 3 of a check.
level_ladder <- function(level) {
  ladder(unlist(txt("levels")), level + 1L, first = 0L)
}

# The three verdicts as steps, from the APA numbers alone to no summary.
verdict_ladder <- function(verdict) {
  catalogue <- verdict_catalogue()
  steps <- vapply(catalogue, \(v) v$title, character(1))
  ladder(steps, match(verdict, names(catalogue)), cumulative = FALSE)
}

verdict_banner <- function(icon_name, title, meaning, class = "info",
                           detail = NULL) {
  div(
    class = paste0("alert alert-", class, " verdict-banner"),
    role = "status",
    div(class = "verdict-icon", icon(icon_name)),
    div(
      div(class = "verdict-title", title),
      div(meaning),
      if (!is.null(detail)) div(class = "verdict-detail", detail)
    )
  )
}

# An error, explained: a heading that says what kind of error it is, the
# message and an optional hint. `error` is the condition, or a message.
error_box <- function(error, hint = NULL) {
  message <- error
  if (inherits(error, "condition")) message <- conditionMessage(error)
  div(
    class = "alert alert-warning", role = "alert",
    tags$b(error_title(error), " "),
    # A message may list the numbers one per line.
    tags$span(style = "white-space: pre-line;", message),
    if (!is.null(hint)) p(class = "mb-0 mt-2", hint)
  )
}

# reprokit marks input mistakes and impossible requests with their own
# classes; anything else is a plain error.
error_title <- function(error) {
  words <- txt("app", "errors")
  if (inherits(error, "reprokit_error_input") || is.character(error)) {
    words$input
  } else if (inherits(error, "reprokit_error_roundtrip")) {
    words$roundtrip
  } else if (inherits(error, "reprokit_impossible")) {
    words$impossible
  } else {
    words$other
  }
}

# A button that opens the next step.
next_button <- function(id, label) {
  actionButton(id, label, icon = icon("arrow-down"),
               class = "btn-light w-100 mt-2")
}

# list(code = "label") as c(label = "code"), for selectInput().
invert <- function(choices) {
  stats::setNames(names(choices), unlist(choices))
}

# A tool: the input panel and the results. Before a run only the input
# panel shows, centred; after a run the inputs move to the left and the
# results fill the rest of the screen. The server switches between the two
# with set_tool_state(). Built by the app rather than with bslib's sidebar,
# whose markup and behaviour differ between bslib versions.
tool_frame <- function(id, inputs, results) {
  div(
    id = id,
    class = "tool is-setup",
    div(class = "tool-inputs", inputs),
    div(class = "tool-results", results) |>
      htmltools::bindFillRole(container = TRUE)
  ) |>
    htmltools::bindFillRole(item = TRUE, container = TRUE)
}

# Shows the results beside the inputs (TRUE) or the inputs alone (FALSE).
# Handled in www/app.js.
set_tool_state <- function(session, has_results) {
  session$sendCustomMessage(
    "tool-state",
    list(id = session$ns("tool"), results = isTRUE(has_results))
  )
}

# Two columns that always show: a narrow one on the left, the rest beside it.
# Used by the practice examples.
practice_frame <- function(side, main) {
  div(
    class = "tool tool-practice has-results",
    div(class = "tool-inputs", side),
    div(class = "tool-results", main) |>
      htmltools::bindFillRole(container = TRUE)
  ) |>
    htmltools::bindFillRole(item = TRUE, container = TRUE)
}

# A result box: the title on a small first line, then the value and its hint.
result_box <- function(title, value, hint = NULL, icon_name = "circle-info",
                       class = NULL) {
  div(
    class = paste("oracle-box", class),
    div(class = "box-title", icon(icon_name), title),
    div(
      class = "box-line",
      tags$span(class = "box-value", value),
      if (!is.null(hint)) tags$span(class = "box-hint", hint)
    )
  )
}

# The three result boxes side by side.
box_strip <- function(...) div(class = "box-strip", ...)

# Format a number for display only (never used to compute anything).
show_number <- function(x, digits = 4L) {
  format(x, digits = digits, nsmall = 0L, scientific = FALSE, trim = TRUE)
}
