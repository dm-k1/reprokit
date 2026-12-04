# Tab: Publish data. For authors who cannot share raw data.
# Layout: before a check, only the three steps show (data, analysis,
# reason). After a check, the steps sit on the left and the results fill the
# rest of the screen, with three result boxes underneath; other data or
# another test goes back to the steps alone. The reason for not sharing is
# optional (ADR 0030): the verdict and the appendix come without one, and
# reprokit's warning about the missing reason is shown with the appendix.
# Every number shown comes from
# reprokit, read through reprokit_output.R; the app only builds the formula
# from the columns the user picks.
#
# `datasets` are the practice datasets (read_practice()$share).

mod_share_ui <- function(id, datasets) {
  ns <- NS(id)
  words <- txt("share")
  tool_frame(
    ns("tool"),
    inputs = tagList(
      div(class = "tool-question",
          tags$b(words$question), " ", words$question_help),
      accordion(
        id = ns("steps"),
        multiple = FALSE,
        open = "data",
        accordion_panel(
          step_title(1, words$steps$data),
          value = "data",
          radioButtons(ns("source"), words$source_label,
                       choices = invert(words$sources)),
          conditionalPanel(
            "input.source == 'demo'", ns = ns,
            selectInput(ns("demo"), words$demo_label,
                        choices = dataset_choices(datasets), width = "100%")
          ),
          conditionalPanel(
            "input.source == 'csv'", ns = ns,
            uiOutput(ns("csv_input")),
            layout_columns(
              radioButtons(
                ns("sep"),
                label_with_help(words$sep_label, words$sep_help),
                c("comma (,)" = ",", "semicolon (;)" = ";", "tab" = "\t")
              ),
              radioButtons(ns("dec"), words$dec_label,
                           c("point (1.5)" = ".", "comma (1,5)" = ","))
            )
          ),
          conditionalPanel(
            "input.source == 'rds'", ns = ns,
            uiOutput(ns("model_input"))
          ),
          tags$details(
            class = "fold",
            tags$summary(words$preview),
            uiOutput(ns("data"))
          ),
          next_button(ns("to_analysis"), words$next_step)
        ),
        accordion_panel(
          step_title(2, words$steps$analysis),
          value = "analysis",
          conditionalPanel(
            "input.source == 'typed'", ns = ns,
            selectInput(ns("typed_test"), words$test_label,
                        choices = test_choices("check"), width = "100%"),
            p(class = "small text-muted", words$typed_numbers),
            uiOutput(ns("typed_form"))
          ),
          conditionalPanel(
            "input.source == 'csv' || input.source == 'demo'", ns = ns,
            selectInput(ns("test"), words$test_label,
                        choices = test_choices("share"), width = "100%"),
            uiOutput(ns("preset_note")),
            uiOutput(ns("columns")),
            uiOutput(ns("options"))
          ),
          conditionalPanel(
            "input.source == 'rds'", ns = ns,
            p(class = "text-muted", words$rds_no_analysis)
          ),
          next_button(ns("to_reason"), words$next_step)
        ),
        accordion_panel(
          step_title(3, words$steps$reason),
          value = "reason",
          conditionalPanel(
            "input.source != 'typed'", ns = ns,
            textAreaInput(ns("sharing_reason"), NULL, width = "100%", rows = 4),
            p(class = "form-text", words$reason_optional),
            numericInput(
              ns("threshold"),
              label_with_help(words$threshold_label, words$threshold_help),
              value = 5, min = 2, step = 1
            )
          ),
          conditionalPanel(
            "input.source == 'typed'", ns = ns,
            p(class = "text-muted", words$typed_no_reason)
          )
        )
      ),
      div(
        class = "sidebar-actions",
        actionButton(ns("go"), words$go, icon = icon("play"),
                     class = "btn-primary btn-lg w-100"),
        p(class = "edit-hint small text-muted", words$edit_hint),
        actionButton(ns("clear"), words$clear, icon = icon("eraser"),
                     class = "btn-link w-100")
      )
    ),
    results = tagList(
      navset_card_underline(
        id = ns("tabs"),
        nav_panel(words$tabs$verdict, value = "verdict",
                  uiOutput(ns("verdict"))),
        nav_panel(words$tabs$appendix, value = "appendix",
                  uiOutput(ns("appendix"))),
        nav_panel(words$tabs$lost, value = "lost", uiOutput(ns("lost")))
      ),
      uiOutput(ns("boxes"), class = "box-row")
    )
  )
}

# Practice datasets for the drop-down: title, with the field in brackets.
dataset_choices <- function(datasets) {
  labels <- vapply(datasets, \(d) paste0(d$title, " (", d$field, ")"),
                   character(1))
  stats::setNames(names(datasets), labels)
}

mod_share_server <- function(id, datasets) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    words <- txt("share")
    result <- reactiveVal(NULL)
    fresh <- reactiveVal(FALSE)
    # The uploaded files. Shiny cannot empty a file input, so "Clear" empties
    # these and draws the file inputs again.
    csv_file <- reactiveVal(NULL)
    model_file <- reactiveVal(NULL)
    cleared <- reactiveVal(0L)
    observeEvent(input$csv, csv_file(input$csv))
    observeEvent(input$model, model_file(input$model))

    output$csv_input <- renderUI({
      cleared()
      fileInput(ns("csv"), words$csv_label, accept = c(".csv", ".txt"))
    })
    output$model_input <- renderUI({
      cleared()
      fileInput(ns("model"),
                label_with_help(words$rds_label, md(words$rds_help)),
                accept = ".rds")
    })

    # "Clear the dataset": everything back to how the tab opens.
    observeEvent(input$clear, {
      csv_file(NULL)
      model_file(NULL)
      cleared(cleared() + 1L)
      result(NULL)
      fresh(FALSE)
      updateRadioButtons(session, "source", selected = "csv")
      updateRadioButtons(session, "sep", selected = ",")
      updateRadioButtons(session, "dec", selected = ".")
      updateSelectInput(session, "test", selected = test_ids("share")[[1L]])
      updateTextAreaInput(session, "sharing_reason", value = "")
      updateNumericInput(session, "threshold", value = 5)
      accordion_panel_open("steps", "data")
    })

    observeEvent(input$to_analysis, accordion_panel_open("steps", "analysis"))
    observeEvent(input$to_reason, accordion_panel_open("steps", "reason"))

    # The results show only when there is a verdict for these data.
    observe(set_tool_state(session, fresh()))
    observeEvent(list(input$source, input$demo, csv_file(), model_file(),
                      input$test, input$typed_test), fresh(FALSE),
                 ignoreInit = TRUE)
    # Picking a practice dataset also picks the analysis its authors ran (only
    # while practice data are the source). Their reason for not sharing stays on
    # the card; the reason box starts empty.
    observeEvent(list(input$source, input$demo), {
      req(identical(input$source, "demo"))
      item <- datasets[[req(input$demo)]]
      updateSelectInput(session, "test", selected = item$analysis$test)
    })

    # Step 1: the data -------------------------------------------------------
    practice_item <- reactive({
      if (identical(input$source, "demo")) datasets[[req(input$demo)]]
    })
    dataset <- reactive({
      switch(
        input$source %||% "",
        demo = practice_item()$data,
        csv = {
          file <- csv_file()
          if (is.null(file)) return(NULL)
          tryCatch(
            utils::read.csv(file$datapath, sep = input$sep,
                            dec = input$dec, check.names = FALSE,
                            stringsAsFactors = TRUE),
            error = \(e) NULL
          )
        },
        NULL
      )
    })
    # The practice dataset's own analysis, while the chosen test is that one.
    preset <- reactive({
      analysis <- practice_item()$analysis
      if (identical(analysis$test, input$test)) analysis
    })

    # Says where the test and columns came from, while they still do.
    output$preset_note <- renderUI({
      if (!is.null(preset())) {
        p(class = "small text-muted", words$preset_note)
      }
    })

    output$data <- renderUI({
      if (identical(input$source, "typed")) {
        return(explain(md(words$typed_explain), icon_name = "circle-info"))
      }
      if (identical(input$source, "rds")) {
        return(explain(md(words$rds_explain), icon_name = "circle-info"))
      }
      d <- dataset()
      if (is.null(d)) {
        if (identical(input$source, "csv") && !is.null(csv_file())) {
          return(error_box(words$read_error, words$read_hint))
        }
        return(p(class = "small text-muted", words$data_empty))
      }
      tagList(
        p(tags$b(fill_in(words$data_rows, rows = nrow(d), cols = ncol(d)))),
        div(class = "table-responsive small", tableOutput(ns("head"))),
        dataset_about(practice_item(), words)
      )
    })
    output$head <- renderTable(utils::head(dataset(), 8L))

    # Step 2, typed numbers: the form of the Check Paper tab (check_form.R),
    # filled in from what the paper reports.
    typed_spec <- reactive(test_entry(req(input$typed_test))$check)
    typed_shape <- reactive(form_shape(typed_spec(), input))
    typed_value <- function(id, from_fill, default = "") {
      isolate(input[[id]]) %||% default
    }
    output$typed_form <- renderUI({
      spec <- typed_spec()
      tagList(
        if (length(unlist(spec$tests)) > 1L) {
          radioButtons(ns("typed_version"), words$version_label,
                       choices = invert(txt("check", "version_choices")[-1L]))
        },
        check_form_ui(ns, spec, typed_shape(), typed_value, input$typed_test)
      )
    })
    # The test code reprokit gets: the one the paper names, else the first.
    typed_code <- function() {
      codes <- unlist(typed_spec()$tests)
      if (isTRUE(input$typed_version %in% codes)) input$typed_version else codes[[1L]]
    }

    # Step 2: the analysis ---------------------------------------------------
    entry <- reactive(test_entry(req(input$test)))

    output$columns <- renderUI({
      d <- dataset()
      if (is.null(d)) return(p(class = "text-muted", words$need_columns))
      roles <- entry()$share$columns
      selects <- list()
      taken <- character()
      for (role in names(roles)) {
        type <- roles[[role]]$type
        choices <- column_choices(d, type)
        optional <- isTRUE(roles[[role]]$optional)
        selected <- preset()$columns[[role]] %||%
          if (optional) "" else default_column(d, type, taken)
        taken <- c(taken, selected)
        # An optional column can be left out of the model.
        if (optional) choices <- c(stats::setNames("", words$none_option), choices)
        selects[[role]] <- selectInput(
          ns(paste0("col_", role)), roles[[role]]$label,
          choices = choices, selected = selected, width = "100%"
        )
      }
      tagList(selects, p(class = "small text-muted", words$columns_note))
    })

    output$options <- renderUI({
      share <- entry()$share
      options <- unlist(share$options)
      tagList(
        if (length(share$versions) > 1L) {
          radioButtons(
            ns("version"),
            label_with_help(words$version_label, words$version_help),
            choices = invert(share$versions),
            selected = preset()$version
          )
        },
        if ("mu" %in% options) {
          numericInput(ns("mu"),
                       label_with_help(words$mu_label, words$mu_help),
                       value = preset()$mu %||% 0)
        },
        if (any(c("tails", "level") %in% options)) {
          layout_columns(
            radioButtons(ns("alternative"), words$tails_label,
                         invert(txt("check", "tail_choices")[-1L])),
            selectInput(ns("conf_level"), words$level_label,
                        c("95%" = 0.95, "90%" = 0.90, "99%" = 0.99))
          )
        },
        if ("correct" %in% options) {
          radioButtons(ns("correct"), words$correct_label,
                       invert(words$correct_choices))
        },
        if ("p0" %in% options) {
          textInput(ns("p0"), label_with_help(words$p0_label, words$p0_help))
        }
      )
    })

    # The formula and arguments for reprokit, from the picked columns.
    analysis <- reactive({
      d <- dataset()
      share <- entry()$share
      cols <- vapply(names(share$columns), function(role) {
        input[[paste0("col_", role)]] %||% NA_character_
      }, character(1))
      # An optional column left empty is not part of the model.
      optional <- vapply(share$columns, \(r) isTRUE(r$optional), logical(1))
      cols <- cols[!(optional[names(cols)] & (is.na(cols) | cols == ""))]
      validate(need(!is.null(d) && !anyNA(cols), words$need_columns))
      problem <- column_problem(input$test, d, cols)
      validate(need(is.null(problem), problem))
      versions <- names(share$versions)
      # Shiny keeps the last value of an input that is no longer shown, so
      # the version counts only if it belongs to this test.
      version <- if (isTRUE(input$version %in% versions)) {
        input$version
      } else {
        versions[[1L]]
      }
      formula_cols <- cols[setdiff(names(cols), unlist(share$column_args))]
      # The regression tests take a fitted model, as the .rds route does.
      if (identical(share$fit, "lm")) {
        fit <- fit_share_model(share_formula(input$test, formula_cols), d)
        if (inherits(fit, "error")) validate(conditionMessage(fit))
        return(list(x = fit, args = list()))
      }
      args <- list(data = d, test = version)
      for (arg in unlist(share$column_args)) args[[arg]] <- cols[[arg]]
      options <- unlist(share$options)
      if ("mu" %in% options) args$mu <- input$mu %||% 0
      if ("tails" %in% options) args$alternative <- input$alternative
      if ("level" %in% options) {
        args$conf_level <- as.numeric(input$conf_level)
      }
      if ("correct" %in% options) {
        args$correct <- identical(input$correct, "TRUE")
      }
      p0 <- trimws(strsplit(input$p0 %||% "", ",", fixed = TRUE)[[1L]])
      if ("p0" %in% options && length(p0) > 0L) {
        args$p0 <- suppressWarnings(as.numeric(p0))
      }
      list(x = share_formula(input$test, formula_cols), args = args)
    })

    # Result ------------------------------------------------------------------
    # What to give sufficient_stats(): a fitted model read from the .rds
    # file, or the formula and arguments built from the picked columns. An
    # error says which step to open.
    share_call <- function() {
      step_error <- function(message, step) {
        structure(class = c("step_error", "error", "condition"),
                  list(message = message, call = NULL, step = step))
      }
      if (identical(input$source, "typed")) {
        collected <- collect_form(input, typed_spec(), typed_shape(),
                                  input$typed_test)
        if (!is.null(collected$problem)) {
          return(step_error(collected$problem, "analysis"))
        }
        if (length(collected$reported) == 0L) {
          return(step_error(txt("check", "need_numbers"), "analysis"))
        }
        return(list(x = typed_code(),
                    args = c(collected$reported, collected$args)))
      }
      if (identical(input$source, "rds")) {
        if (is.null(model_file())) {
          return(step_error(words$need_model, "data"))
        }
        model <- tryCatch(readRDS(model_file()$datapath), error = identity)
        if (inherits(model, "error")) {
          return(step_error(conditionMessage(model), "data"))
        }
        return(list(x = model, args = list()))
      }
      a <- tryCatch(analysis(), error = identity)
      if (inherits(a, "error")) {
        return(step_error(conditionMessage(a), "analysis"))
      }
      a
    }

    observeEvent(input$go, {
      call <- share_call()
      if (inherits(call, "error")) {
        showNotification(conditionMessage(call), type = "error")
        accordion_panel_open("steps", call$step %||% "data")
        return()
      }
      threshold <- if (isTRUE(input$threshold >= 2)) input$threshold else 5
      # Some analyses take reprokit a few seconds; say that it is working.
      result(withProgress(
        message = words$working,
        share_verdict(call$x, call$args, threshold)
      ))
      fresh(TRUE)
      nav_select("tabs", "verdict")
    })

    shown <- reactive({
      req(fresh())
      result()
    })
    # The result read into the app's fixed shape (reprokit_output.R).
    view <- reactive({
      s <- shown()
      req(!inherits(s, "error"))
      share_view(s)
    })

    output$boxes <- renderUI({
      req(!inherits(shown(), "error"))
      share_boxes(view(), words)
    })

    output$verdict <- renderUI({
      s <- shown()
      if (inherits(s, "error")) {
        return(error_box(s))
      }
      share_verdict_ui(view(), words)
    })

    output$lost <- renderUI(share_lost_ui(view(), words))

    # The appendix waits until the effect-size formula is declared, for
    # every test that has more than one: readers need it.
    choice_specs <- reactive({
      v <- view()
      req(appendix_possible(v$verdict), !v$typed)
      appendix_choice_specs(v$handler)
    })
    convention_missing <- reactive({
      isTRUE(choice_specs()$convention$required) &&
        !nzchar(input$convention %||% "")
    })
    # The further numbers this result offers. Shiny keeps the last value of an
    # input that is no longer shown, so only the ones on offer count.
    extras_offered <- reactive({
      req(appendix_possible(view()$verdict), !view()$typed)
      appendix_extra_choices(shown())
    })
    appendix_lines <- reactive({
      req(!convention_missing())
      share_appendix(
        shown(),
        sharing_reason = input$sharing_reason,
        choices = list(convention = input$convention,
                       ss_type = input$ss_type,
                       level = input$ci_level),
        extra = intersect(input$extra, extras_offered())
      )
    })

    output$appendix <- renderUI({
      v <- view()
      if (v$typed) {
        return(explain(md(words$appendix_typed), icon_name = "lock"))
      }
      if (!appendix_possible(v$verdict)) {
        return(explain(p(words$appendix_refused), icon_name = "lock"))
      }
      layout_columns(
        col_widths = c(4, 8),
        div(
          tags$h5(words$choices_title),
          p(class = "small", words$choices_text),
          appendix_choice_inputs(ns, v$handler, choice_specs(), words,
                                 extras_offered()),
          explain(title = words$appendix_blocks_title,
                  md(words$appendix_blocks), icon_name = "list-ol")
        ),
        uiOutput(ns("appendix_preview"))
      )
    })

    output$appendix_preview <- renderUI({
      if (convention_missing()) {
        return(explain(p(words$appendix_wait), icon_name = "hand-point-left"))
      }
      a <- appendix_lines()
      if (inherits(a, "error")) return(error_box(a))
      tagList(
        appendix_check_ui(a, words),
        appendix_warnings_ui(a, words),
        downloadButton(ns("download"), words$download,
                       class = "btn-primary mb-3"),
        div(class = "appendix-preview", md(a))
      )
    })

    output$download <- downloadHandler(
      filename = function() "appendix-sufficient-statistics.md",
      content = function(file) {
        writeLines(enc2utf8(unclass(appendix_lines())), file, useBytes = TRUE)
      }
    )

    # Steps may be folded away and the results hidden; their inputs and
    # outputs must exist anyway.
    for (name in c("csv_input", "model_input", "typed_form", "columns",
                   "options", "data",
                   "head", "verdict", "appendix", "lost", "boxes")) {
      outputOptions(output, name, suspendWhenHidden = FALSE)
    }

    invisible(result)
  })
}

# Pieces of the results --------------------------------------------------------

dataset_about <- function(item, words) {
  if (is.null(item)) return(explain(p(words$csv_help)))
  explain(
    title = item$title,
    p(item$story),
    tags$h6(words$codebook),
    tags$dl(
      class = "codebook",
      lapply(names(item$codebook), function(column) {
        tagList(tags$dt(tags$code(column)), tags$dd(item$codebook[[column]]))
      })
    ),
    icon_name = "table"
  )
}

share_boxes <- function(v, words) {
  boxes <- words$boxes
  verdict <- verdict_words(v$verdict, v$reason)
  passed <- v$disclosure$passed
  box_strip(
    result_box(boxes$verdict, verdict$short, NULL, verdict$icon,
               paste0("box-", verdict$class)),
    result_box(boxes$publish, share_publish_text(v, words), NULL, "file-lines"),
    if (v$typed) {
      result_box(boxes$disclosure, words$disclosure_none, NULL, "shield-halved")
    } else if (identical(v$verdict, "summaries_insufficient") &&
               !isFALSE(v$disclosure$passed)) {
      # No summaries are stored, so no disclosure check ran.
      result_box(boxes$disclosure, words$disclosure_na,
                 words$disclosure_na_text, "shield-halved")
    } else {
      result_box(
        boxes$disclosure,
        if (passed) words$disclosure_passed else words$disclosure_flagged,
        paste(unique(c(v$disclosure$checked, v$disclosure$problems)),
              collapse = "; "),
        if (passed) "shield-halved" else "triangle-exclamation",
        if (passed) NULL else "box-warning"
      )
    }
  )
}

# What to publish: reprokit's list when summaries can stand in for the data,
# otherwise the raw data.
share_publish_text <- function(v, words) {
  if (!appendix_possible(v$verdict)) return(words$publish_raw)
  if (nzchar(v$publish)) v$publish else "\u2014"
}

share_verdict_ui <- function(v, words) {
  verdict <- verdict_words(v$verdict, v$reason)
  layout_columns(
    col_widths = c(6, 6),
    div(
      tags$h6(words$ladder_title),
      verdict_ladder(v$verdict),
      verdict_banner(
        verdict$icon, verdict$title, verdict$meaning, verdict$class,
        detail = if (nzchar(v$reason)) {
          tagList(tags$b(paste0(words$verdict_why, ": ")), v$reason)
        }
      ),
      share_additions_ui(v$additions, words),
      if (v$typed) {
        explain(md(words$typed_next), icon_name = "arrow-right")
      } else if (appendix_possible(v$verdict)) {
        explain(md(words$suffice_next), icon_name = "arrow-right")
      } else {
        explain(
          title = words$instead_title,
          tags$ol(lapply(unlist(words$instead), tags$li)),
          icon_name = "signs-post"
        )
      }
    ),
    div(
      if (!v$typed && (!identical(v$verdict, "summaries_insufficient") ||
                         isFALSE(v$disclosure$passed))) {
        explain(
          title = words$boxes$disclosure,
          p(fill_in(words$disclosure_text,
                    threshold = as_text(v$disclosure$threshold))),
          if (length(v$disclosure$checked) > 0L) {
            p(fill_in(words$disclosure_checked,
                      checked = paste(v$disclosure$checked, collapse = "; ")))
          },
          if (length(v$disclosure$problems) > 0L) {
            tags$ul(lapply(v$disclosure$problems, tags$li))
          },
          icon_name = "shield-halved"
        )
      },
      explain(p(txt("reminders", "standard")), icon_name = "scale-balanced"),
      other_fields_ui(v$other)
    )
  )
}

# The numbers beyond the APA set the result needs, with why and whether the
# data already give them.
share_additions_ui <- function(additions, words) {
  if (nrow(additions) == 0L) return(NULL)
  status_text <- function(status, range) {
    template <- words$addition_status[[status]]
    if (is.null(template)) return(code_words(status))
    fill_in(template, range = range)
  }
  explain(
    title = words$additions_title,
    p(class = "small", words$additions_text),
    tags$ul(lapply(seq_len(nrow(additions)), function(i) {
      a <- additions[i, ]
      tags$li(
        tags$b(quantity_label(a$quantity)),
        if (nzchar(a$status)) {
          tags$span(class = "text-muted",
                    paste0(" (", status_text(a$status, a$range), ")"))
        },
        if (nzchar(a$why)) paste0(": ", a$why)
      )
    })),
    icon_name = "circle-plus"
  )
}

share_lost_ui <- function(v, words) {
  layout_columns(
    col_widths = c(6, 6),
    div(
      tags$h5(words$lost_title),
      tags$ul(lapply(c(v$lost, words$lost_always), tags$li))
    ),
    explain(
      title = words$instead_title,
      tags$ol(lapply(unlist(words$instead), tags$li)),
      icon_name = "signs-post"
    )
  )
}

# The completed step after the verdict: the appendix was checked with reprokit at the
# precision it prints (the result reprokit keeps on the appendix), with the counts per
# status and the reason for every number that cannot be checked.
appendix_check_ui <- function(appendix, words) {
  check <- attr(appendix, "check")
  if (is.null(check)) return(NULL)
  count <- function(status) sum(check$status == status)
  open <- check[check$status == "not checkable", , drop = FALSE]
  base <- sub(":.*$", "", open$quantity)
  explain(
    title = words$check_step_title,
    p(class = "mb-1",
      fill_in(words$check_step_counts, verified = count("verified"),
              coherent_descriptives = count("coherent with the descriptives"),
              coherent_results = count("coherent with the results"),
              not_checkable = count("not checkable"))),
    if (nrow(open) > 0L) {
      reasons <- unique(open$reason)
      tagList(
        p(class = "mb-1 small", words$check_step_open),
        tags$ul(class = "small mb-0", lapply(reasons, function(reason) {
          tags$li(tags$b(paste(unique(quantity_label(base[open$reason == reason])),
                               collapse = ", ")), ": ", reason)
        }))
      )
    },
    icon_name = "circle-check"
  )
}

# What reprokit warned about while writing the appendix (for example that no
# reason was given), in its own words, next to the download.
appendix_warnings_ui <- function(appendix, words) {
  notes <- attr(appendix, "reprokit_warnings")
  if (length(notes) == 0L) return(NULL)
  div(
    class = "alert alert-warning", role = "alert",
    tags$b(words$appendix_notes_title),
    lapply(notes, p, class = "mb-0 mt-1")
  )
}

appendix_choice_inputs <- function(ns, handler, specs, words,
                                   extras = character()) {
  if (length(specs) == 0L && length(extras) == 0L) {
    return(p(class = "text-muted", words$choices_none))
  }
  tagList(
    if (!is.null(specs$convention)) {
      selectInput(
        ns("convention"), words$convention_label,
        choices = c(stats::setNames("", words$not_declared),
                    convention_choices(handler)),
        width = "100%"
      )
    },
    if (!is.null(specs$ss_type)) {
      selectInput(
        ns("ss_type"),
        label_with_help(words$ss_type_label, words$ss_type_help),
        choices = convention_choices(handler, "ss_type",
                                     default_label = words$default_label),
        selected = "",
        width = "100%"
      )
    },
    if (!is.null(specs$level)) {
      selectInput(
        ns("ci_level"), words$ci_level_label,
        choices = c(stats::setNames("", words$not_declared),
                    "95%" = "0.95", "90%" = "0.90", "99%" = "0.99"),
        width = "100%"
      )
    },
    if (length(extras) > 0L) {
      checkboxGroupInput(
        ns("extra"),
        label_with_help(words$extras_label, words$extras_help),
        choices = extras,
        width = "100%"
      )
    }
  )
}
