# Tab: Check Paper (opens first). Readers type in the numbers a paper
# reports; reprokit::check_reported() says whether they fit together.
# Layout: before a check, only the three steps show (test, numbers, claims).
# After a check, the steps sit on the left and the results fill the rest of
# the screen, with three result boxes underneath. A new test, a practice
# example or "Clear" goes back to the steps alone.
# Wording rule: "consistent / inconsistent with the reported statistics",
# never "wrong"; an inconsistency never says which number is off.


mod_check_ui <- function(id) {
  ns <- NS(id)
  words <- txt("check")
  tool_frame(
    ns("tool"),
    inputs = tagList(
      accordion(
        id = ns("steps"),
        multiple = FALSE,
        open = "test",
        accordion_panel(
          step_title(1, words$steps$test),
          value = "test",
          selectInput(ns("test"), NULL, choices = test_choices("check"),
                      width = "100%"),
          uiOutput(ns("test_help")),
          actionButton(ns("example"), words$example,
                       icon = icon("book-open"),
                       class = "btn-outline-primary w-100 mb-2"),
          next_button(ns("to_numbers"), words$next_step)
        ),
        accordion_panel(
          step_title(2, words$steps$numbers),
          value = "numbers",
          p(class = "small text-muted", words$numbers_subtitle),
          uiOutput(ns("loaded")),
          uiOutput(ns("form")),
          tags$details(
            class = "fold",
            tags$summary(words$exact_title),
            p(words$exact_text)
          ),
          uiOutput(ns("apa_set")),
          next_button(ns("to_claims"), words$next_step)
        ),
        accordion_panel(
          step_title(3, words$steps$claims),
          value = "claims",
          p(class = "small", words$claims_help),
          uiOutput(ns("claims"))
        )
      ),
      div(
        class = "sidebar-actions",
        actionButton(ns("go"), words$go, icon = icon("play"),
                     class = "btn-primary btn-lg w-100"),
        p(class = "edit-hint small text-muted", words$edit_hint),
        actionButton(ns("clear"), words$clear,
                     icon = icon("eraser"), class = "btn-link w-100")
      )
    ),
    results = tagList(
      navset_card_underline(
        id = ns("tabs"),
        nav_panel(words$tabs$result, value = "result",
                  uiOutput(ns("result"))),
        nav_panel(words$tabs$numbers_detail, value = "detail",
                  uiOutput(ns("detail"))),
        nav_panel(words$tabs$choices, value = "choices",
                  uiOutput(ns("choices")))
      ),
      uiOutput(ns("boxes"), class = "box-row")
    )
  )
}

mod_check_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    spec <- reactive(test_entry(req(input$test))$check)

    # Numbers put into the form by an example, a practice card or "Clear":
    # list(test, reported, args, claims, note). They apply to the form of
    # their own test only and are dropped as soon as the user picks another
    # test or form size, so they never overwrite what the user typed. The
    # form is rendered with them as its values, so they appear whatever the
    # timing of the browser.
    filled <- reactiveVal(NULL)
    # The last check, and whether it belongs to the numbers in the form.
    outcome <- reactiveVal(NULL)
    fresh <- reactiveVal(FALSE)

    fill <- function(test, reported = list(), args = list(), claims = list(),
                     note = NULL) {
      filled(list(test = test, reported = reported, args = args,
                  claims = claims, note = note, at = Sys.time()))
      fresh(FALSE)
      updateSelectInput(session, "test", selected = test)
      accordion_panel_open("steps", "numbers")
    }
    current_fill <- reactive({
      f <- filled()
      if (!is.null(f) && identical(f$test, input$test)) f
    })
    shape <- reactive(form_shape(spec(), input, current_fill()))

    observeEvent(input$test, {
      if (!identical(filled()$test, input$test)) filled(NULL)
      fresh(FALSE)
    }, ignoreInit = TRUE)
    observeEvent(
      list(input$shape_cells, input$shape_rows, input$shape_cols,
           input$shape_terms),
      {
        f <- current_fill()
        if (is.null(f)) return()
        if (!identical(form_shape(spec(), input, f),
                       form_shape(spec(), input, NULL))) {
          filled(NULL)
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(input$example, {
      ex <- app_store$examples[[input$test]]
      fill(input$test, parse_reported(ex$reported),
           args = ex[intersect(names(ex), c("mu", "k", "effect"))],
           note = ex$note)
    })
    observeEvent(input$clear, fill(input$test))
    observeEvent(input$to_numbers, accordion_panel_open("steps", "numbers"))
    observeEvent(input$to_claims, accordion_panel_open("steps", "claims"))

    # The results show only when there is a result for this test.
    observe(set_tool_state(session, fresh()))

    # The value a field starts with: the filled-in one, or what it holds now.
    value_for <- function(id, from_fill, default = "") {
      f <- current_fill()
      if (!is.null(f)) return(from_fill(f) %||% default)
      isolate(input[[id]]) %||% default
    }

    # Sidebar -------------------------------------------------------------
    output$test_help <- renderUI({
      entry <- test_entry(input$test)
      explain(
        title = entry$technical,
        p(tags$i("Example: "), entry$example),
        icon_name = "circle-info"
      )
    })

    output$claims <- renderUI({
      spec <- spec()
      claim <- function(kind) {
        value_for(paste0("claim_", kind), \(f) f$claims[[kind]])
      }
      inputs <- list(
        if (length(unlist(spec$tests)) > 1L) {
          selectInput(ns("claim_version"), txt("check", "version_label"),
                      choices = invert(txt("check", "version_choices")),
                      selected = claim("version"))
        },
        if ("tail" %in% unlist(spec$claims)) {
          selectInput(ns("claim_tail"), txt("check", "tail_label"),
                      choices = invert(txt("check", "tail_choices")),
                      selected = claim("tail"))
        }
      )
      inputs <- Filter(Negate(is.null), inputs)
      if (length(inputs) == 0L) {
        return(p(class = "text-muted", txt("check", "nothing_to_claim")))
      }
      tagList(inputs)
    })

    # Step 2: the numbers -----------------------------------------------------
    output$form <- renderUI({
      check_form_ui(ns, spec(), shape(), value_for, input$test)
    })

    output$loaded <- renderUI({
      note <- current_fill()$note
      if (is.null(note)) return(NULL)
      explain(
        title = txt("check", "loaded_title"),
        p(note),
        md(txt("check", "loaded_text")),
        icon_name = "book-open"
      )
    })

    output$apa_set <- renderUI({
      row <- coverage_row(input$test)
      if (is.null(row)) return(NULL)
      explain(
        title = test_entry(input$test)$technical,
        p(tags$b(txt("check", "test_reports")), paste0(row$apa, ".")),
        if (row$missing != "\u2014") {
          p(tags$b(txt("check", "test_missing")), paste0(row$missing, "."))
        },
        icon_name = "clipboard-list"
      )
    })

    # Running the check -----------------------------------------------------
    observeEvent(input$go, {
      collected <- collect_form(input, spec(), shape(), input$test)
      if (!is.null(collected$problem)) {
        showNotification(collected$problem, type = "error")
        return()
      }
      if (length(collected$reported) == 0L) {
        showNotification(txt("check", "need_numbers"), type = "error")
        return()
      }
      outcome(withProgress(
        message = txt("check", "working"),
        check_numbers(input$test, collected$reported, collected$args,
                      claimed = input$claim_version %||% "")
      ))
      outcome_claims(list(tail = input$claim_tail %||% ""))
      fresh(TRUE)
      accordion_panel_open("steps", "numbers")
      nav_select("tabs", "result")
    })
    outcome_claims <- reactiveVal(list())

    shown <- reactive({
      req(fresh())
      outcome()
    })

    output$boxes <- renderUI({
      r <- shown()
      if (inherits(r, "error")) return(NULL)
      check_boxes(r)
    })

    output$result <- renderUI({
      r <- shown()
      if (inherits(r, "error")) {
        return(error_box(r, txt("check", "error_hint")))
      }
      layout_columns(
        col_widths = c(6, 6),
        div(
          check_verdict_ui(r),
          check_version_note(r),
          # An inconsistent verdict already says this; the others need it.
          if (check_state(r$result) != "inconsistent") {
            explain(title = txt("check", "fair_title"),
                    p(txt("reminders", "inconsistency")),
                    icon_name = "scale-balanced")
          }
        ),
        div(
          check_level_ui(r$result),
          check_unreported_ui(r$result),
          check_notes_ui(r$result),
          other_fields_ui(r$result$other)
        )
      )
    })

    output$detail <- renderUI({
      r <- shown()
      req(!inherits(r, "error"))
      check_numbers_table(r$result$numbers)
    })

    output$choices <- renderUI({
      r <- shown()
      req(!inherits(r, "error"))
      check_choices_ui(r, outcome_claims())
    })

    # Steps may be folded away and the results hidden; their inputs and
    # outputs must exist anyway.
    for (name in c("claims", "form", "loaded", "apa_set", "result", "detail",
                   "choices", "boxes")) {
      outputOptions(output, name, suspendWhenHidden = FALSE)
    }

    invisible(outcome)
  })
}

# Pieces of the results --------------------------------------------------------

check_boxes <- function(r) {
  words <- txt("check", "boxes")
  x <- r$result
  state <- check_state(x)
  verdict <- txt("check", "verdicts", state)
  counts <- status_counts(x$numbers)
  box_strip(
    result_box(words$verdict, verdict$short, NULL,
               c(consistent = "circle-check", inconsistent = "circle-xmark",
                 unchecked = "circle-question")[[state]],
               paste0("box-", state)),
    result_box(words$level, fill_in(words$level_value, level = x$level),
               level_words(x$level), "layer-group"),
    result_box(
      words$numbers,
      fill_in(words$numbers_value, checked = counts$checked,
              total = counts$total),
      fill_in(words$numbers_hint, inconsistent = counts$inconsistent,
              unconfirmed = counts$unconfirmed),
      "list-check"
    )
  )
}

check_state <- function(x) {
  if (!isTRUE(x$checked)) return("unchecked")
  if (isTRUE(x$consistent)) "consistent" else "inconsistent"
}

check_verdict_ui <- function(r) {
  state <- check_state(r$result)
  words <- txt("check", "verdicts", state)
  meaning <- words$text %||% txt("reminders", "inconsistency")
  icons <- c(consistent = "circle-check", inconsistent = "circle-xmark",
             unchecked = "circle-question")
  classes <- c(consistent = "success", inconsistent = "danger",
               unchecked = "secondary")
  verdict_banner(icons[[state]], words$title, meaning, classes[[state]])
}

# For a test with two versions (Student, Welch): what the numbers fit,
# compared with what the paper says.
check_version_note <- function(r) {
  if (length(r$fits) < 2L) return(NULL)
  words <- txt("check", "version_note")
  fits <- names(r$fits)[r$fits]
  claimed <- r$claimed
  text <- if (nzchar(claimed) && !isTRUE(r$fits[[claimed]]) &&
                length(fits) > 0L) {
    fill_in(words$fits_other, claimed = variant_label(claimed),
            other = variant_label(fits))
  } else if (length(fits) == 2L) {
    words$both
  } else if (length(fits) == 1L && !nzchar(claimed)) {
    fill_in(words$one, fits = variant_label(fits))
  } else if (length(fits) == 0L) {
    words$none
  }
  if (is.null(text)) return(NULL)
  explain(title = txt("variant_kinds", "test"), p(text),
          icon_name = "code-compare")
}

check_level_ui <- function(x) {
  words <- txt("check")
  card(
    card_header(
      words$level_title, " ",
      help_icon(words$level_help)
    ),
    card_body(
      level_ladder(x$level),
      if (nzchar(x$ceiling)) p(class = "small text-muted mb-2", x$ceiling),
      if (nrow(x$missing) > 0L) {
        explain(
          title = words$raise_title,
          tags$ul(lapply(seq_len(nrow(x$missing)), function(i) {
            row <- x$missing[i, ]
            range <- if (is.na(row$implied_range) ||
                           !nzchar(as_text(row$implied_range))) {
              "."
            } else {
              fill_in(words$raise_range, range = row$implied_range)
            }
            together <- if (isTRUE(as.logical(row$together))) {
              paste0(" (", words$together_note, ")")
            }
            tags$li(paste0(
              fill_in(words$raise_item,
                      quantity = paste(quantity_label(
                        strsplit(row$quantity, ",\\s*")[[1L]]
                      ), collapse = ", "),
                      level = row$would_reach_level),
              together, range
            ))
          })),
          icon_name = "arrow-trend-up"
        )
      }
    )
  )
}

check_unreported_ui <- function(x) {
  implied <- x$implied
  derived <- x$implied_inputs
  if (length(implied) == 0L && length(derived) == 0L) return(NULL)
  words <- txt("check")
  explain(
    title = words$unreported_title,
    if (length(implied) > 0L) {
      tagList(
        p(words$unreported_text),
        tags$ul(lapply(names(implied), function(q) {
          range <- implied[[q]]
          tags$li(tags$b(quantity_label(q)), ": ",
                  show_number(range$lower), " to ", show_number(range$upper))
        }))
      )
    },
    if (length(derived) > 0L) {
      tagList(
        p(words$derived_text),
        tags$ul(lapply(names(derived), function(q) {
          d <- derived[[q]]
          lower <- as_text(get_field(d, "lower", ""))
          upper <- as_text(get_field(d, "upper", ""))
          value <- if (identical(lower, upper)) {
            lower
          } else {
            paste(lower, "to", upper)
          }
          from <- as_text(get_field(d, "from", ""))
          if (nzchar(from)) from <- quantity_label(from)
          tags$li(fill_in(words$derived_item, quantity = quantity_label(q),
                          value = value, from = from))
        }))
      )
    },
    icon_name = "arrows-left-right-to-line"
  )
}

# reprokit's own notes on the check, if any.
check_notes_ui <- function(x) {
  if (length(x$notes) == 0L) return(NULL)
  explain(title = txt("app", "notes_title"),
          tags$ul(lapply(x$notes, tags$li)), icon_name = "note-sticky")
}

check_numbers_table <- function(numbers) {
  words <- txt("check", "columns")
  div(
    class = "table-responsive",
    tags$table(
      class = "table table-sm numbers-table",
      tags$thead(tags$tr(lapply(
        c(words$number, words$reported, words$descriptives, words$results),
        tags$th
      ))),
      tags$tbody(lapply(seq_len(nrow(numbers)), function(i) {
        tags$tr(
          # The overall status sits under the number, as a badge.
          tags$td(quantity_label(numbers$quantity[i]), tags$br(),
                  status_badge(numbers$status[i])),
          tags$td(numbers$reported[i]),
          tags$td(check_cell(numbers$descriptives[i], numbers$descriptives_against[i],
                             numbers$descriptives_range[i])),
          tags$td(check_cell(numbers$results[i], numbers$results_against[i],
                             numbers$results_range[i]))
        )
      }))
    )
  )
}

check_choices_ui <- function(r, claims) {
  words <- txt("check")
  variants <- r$result$variants
  # A two-version test was checked once per version: show both.
  if (length(r$fits) > 1L) {
    variants$test <- data.frame(variant = names(r$fits), fits = unname(r$fits))
  }
  kinds <- Filter(\(kind) NROW(variants[[kind]]) > 0L, names(variants))
  rows <- lapply(kinds, function(kind) {
    v <- variants[[kind]]
    tags$tr(
      tags$th(txt("variant_kinds")[[kind]] %||% kind),
      tags$td(lapply(seq_len(nrow(v)), function(i) {
        fits <- isTRUE(v$fits[i])
        tags$span(
          class = paste0("badge me-1 mb-1 text-bg-",
                         if (fits) "success" else "light"),
          icon(if (fits) "check" else "xmark"), " ",
          variant_label(v$variant[i])
        )
      }))
    )
  })
  layout_columns(
    col_widths = c(7, 5),
    if (length(rows) > 0L) {
      tags$table(class = "table table-sm", tags$tbody(rows))
    } else {
      p(class = "text-muted", words$choices_none)
    },
    div(
      check_claims_ui(variants, claims),
      explain(p(words$choices_help), icon_name = "circle-info")
    )
  )
}

check_claims_ui <- function(variants, claims) {
  claim <- claims$tail %||% ""
  v <- variants$tail
  if (!nzchar(claim) || is.null(v) || nrow(v) == 0L) return(NULL)
  words <- txt("check")
  fitting <- v$variant[v$fits]
  text <- if (claim %in% fitting) {
    fill_in(words$claim_fits, claim = variant_label(claim))
  } else {
    fits <- if (length(fitting) > 0L) {
      paste(variant_label(fitting), collapse = ", ")
    } else {
      words$none_of_them
    }
    fill_in(words$claim_misfit, claim = variant_label(claim), fits = fits)
  }
  explain(title = words$claims_title, md(text), icon_name = "code-compare")
}
