# Tab: "Practice examples". Fictional psychology studies, one YAML file each
# in app/practice/ (see practice/README.md): papers to check (`check-*.yml`)
# and datasets to share (`share-*.yml`, data in practice/data/). The sidebar
# lists them; the story and the task sit side by side. The cards never say
# which kind of case they are; the answer stays folded until it is opened.

# All examples in `dir`, as list(check = list(id = item, ...), share = ...).
# A share example also gets its data (`data`) and file path (`path`).
read_practice <- function(dir) {
  pattern <- "^(check|share)-.*\\.ya?ml$"
  files <- sort(list.files(dir, pattern = pattern, full.names = TRUE))
  items <- lapply(files, function(file) {
    item <- read_yaml_keep_words(file)
    item$id <- tools::file_path_sans_ext(basename(file))
    if (identical(item$type, "share")) {
      item$path <- file.path(dir, "data", item$file)
      item$data <- utils::read.csv(item$path, stringsAsFactors = TRUE)
    }
    item
  })
  names(items) <- vapply(items, \(item) item$id, character(1))
  types <- vapply(items, \(item) item$type, character(1))
  list(check = items[types == "check"], share = items[types == "share"])
}

mod_practice_ui <- function(id, practice) {
  ns <- NS(id)
  words <- txt("practice")
  titles <- function(items) {
    stats::setNames(names(items), vapply(items, \(x) x$title, character(1)))
  }
  practice_frame(
    side = tagList(
      p(class = "small", words$intro),
      radioButtons(ns("kind"), NULL, choices = invert(words$kinds),
                   inline = TRUE),
      conditionalPanel(
        "input.kind == 'check'", ns = ns,
        radioButtons(ns("pick_check"), words$pick_label,
                     choices = titles(practice$check))
      ),
      conditionalPanel(
        "input.kind == 'share'", ns = ns,
        radioButtons(ns("pick_share"), words$pick_label,
                     choices = titles(practice$share))
      )
    ),
    main = uiOutput(ns("example"), fill = TRUE)
  )
}

mod_practice_server <- function(id, practice) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    words <- txt("practice")

    current <- reactive({
      kind <- req(input$kind)
      pick <- req(input[[paste0("pick_", kind)]])
      practice[[kind]][[pick]]
    })

    output$example <- renderUI(example_card(current(), words, ns))

    output$download <- downloadHandler(
      filename = function() current()$file,
      content = function(file) file.copy(current()$path, file)
    )
  })
}

# One example, in one card: the field on top; inside, the title, the story,
# what was printed (or what is in the file), the reason for not sharing, the
# task and the folded answer.
example_card <- function(item, words, ns) {
  check <- identical(item$type, "check")
  card(
    class = "example-card",
    card_header(class = "example-field", item$field),
    card_body(
      tags$h4(class = "example-title", item$title),
      p(item$story),
      if (!is.null(item$source)) {
        p(class = "small text-muted", tags$strong(words$source), item$source)
      },
      if (check) {
        tagList(
          tags$h6(words$as_printed),
          tags$figure(class = "as-printed", item$as_printed),
          # A published example has no invented reason for not sharing.
          if (!is.null(item$scenario_reason)) {
            tagList(quote_block(words$reason, item$scenario_reason),
                    reason_guide(words))
          }
        )
      } else {
        tagList(
          tags$h6(fill_in(words$rows, rows = nrow(item$data))),
          tags$dl(
            class = "codebook",
            lapply(names(item$codebook), function(column) {
              tagList(tags$dt(tags$code(column)),
                      tags$dd(item$codebook[[column]]))
            })
          ),
          quote_block(item$reason_label,
                      item$plan %||% quoted(item$scenario_reason)),
          # Judging the reason is part of the exercise; a card about authors who
          # do share has no reason to judge.
          if (is.null(item$plan)) reason_guide(words)
        )
      },
      tags$h6(icon("pen"), words$task),
      p(class = "lead-task", item$question),
      if (!check) {
        downloadButton(ns("download"), words$download,
                       class = "btn-outline-primary mb-3")
      },
      accordion(
        open = FALSE,
        accordion_panel(words$answer, p(item$answer), icon = icon("key"))
      )
    )
  )
}

quoted <- function(text) paste0("\u201c", trimws(text), "\u201d")

# How to judge a reason for not sharing, folded under the reason. A plain
# fold-out, so opening it never closes anything else.
reason_guide <- function(words) {
  tags$details(
    class = "fold",
    tags$summary(words$reason_guide_title),
    md(words$reason_guide)
  )
}

quote_block <- function(label, text) {
  tagList(tags$h6(label), tags$blockquote(class = "example-quote", text))
}
