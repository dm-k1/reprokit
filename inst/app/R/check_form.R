# The number-entry form of the Check Paper tab, built from a test's
# `check` entry in text/tests.yml. Four kinds of block:
#
#   cells   one value per group or condition  (inputs cell_<q>_<i>)
#   matrix  one value per cell of a table     (inputs mat_<q>_<row>_<col>)
#   terms   one value per coefficient or path (inputs term_<q>_<j>)
#   single  one value                         (inputs num_<q>)
#   moments the regression family's descriptives: a variables table (mean and
#           SD per variable, inputs mom_m_<i>, mom_sd_<i>) and a correlation
#           grid (inputs mom_r_<i>_<j>, i > j), in the complementary block
#
# plus test arguments (arg_mu, arg_k, arg_effect) and, where the size is up
# to the user, shape inputs (shape_cells, shape_rows, shape_cols, shape_terms).
# collect_form() turns the inputs back into check_reported() arguments. Only
# text is moved around here; numbers stay strings, as reprokit wants them.

# Shapes -----------------------------------------------------------------------

# A size in the catalogue is a number, or [min, max, default].
size_range <- function(size) {
  size <- unlist(size)
  if (length(size) == 1L) size else seq(size[[1L]], size[[2L]])
}

size_default <- function(size) {
  size <- unlist(size)
  if (length(size) == 1L) size else size[[3L]]
}

# The size of each block: from the filled-in values when there are any,
# else from the shape inputs, else the default.
form_shape <- function(spec, input, filled = NULL) {
  reported <- filled$reported
  pick <- function(size, id, from_fill) {
    fixed <- size_default(size)
    if (length(unlist(size)) == 1L) return(fixed)
    if (!is.null(from_fill) && length(from_fill) == 1L) return(from_fill)
    chosen <- suppressWarnings(as.integer(input[[id]]))
    if (length(chosen) == 1L && chosen %in% size_range(size)) chosen else fixed
  }
  first_of <- function(quantities, measure) {
    present <- Filter(Negate(is.null), reported[unlist(quantities)])
    if (length(present) > 0L) measure(present[[1L]])
  }
  shape <- list()
  if (!is.null(spec$cells)) {
    from_fill <- first_of(spec$cells$quantities, length)
    shape$cells <- pick(spec$cells$count, "shape_cells", from_fill)
  }
  if (!is.null(spec$matrix)) {
    shape$rows <- pick(spec$matrix$rows, "shape_rows",
                       first_of(spec$matrix$quantities, nrow))
    shape$cols <- pick(spec$matrix$cols, "shape_cols",
                       first_of(spec$matrix$quantities, ncol))
  }
  if (!is.null(spec$terms)) {
    from_fill <- first_of(spec$terms$quantities, length)
    shape$terms <- pick(spec$terms$count, "shape_terms", from_fill)
  }
  shape
}

# Rendering --------------------------------------------------------------------

# `value_for(id, from_fill, default)` gives a field's starting value: the
# filled-in one, or what the field holds now.
check_form_ui <- function(ns, spec, shape, value_for, test = "") {
  tagList(
    shape_inputs(ns, spec, shape),
    if (!is.null(spec$cells)) cells_block(ns, spec$cells, shape, value_for),
    if (!is.null(spec$matrix)) matrix_block(ns, spec$matrix, shape, value_for),
    if (!is.null(spec$terms)) terms_block(ns, spec$terms, shape, value_for),
    single_block(ns, unlist(spec$single), value_for),
    args_block(ns, unlist(spec$args), value_for),
    complementary_block(ns, spec, shape, value_for, complementary_fields(test))
  )
}

# The complementary statistics (reprokit::complementary_stats()): what a paper
# may report beyond the APA set that the check can use. Each kind of quantity
# is drawn like the main form draws it, so the APA boxes stay the first thing
# seen. Nothing is drawn for a test with none.
complementary_block <- function(ns, spec, shape, value_for, fields) {
  if (nrow(fields) == 0L && is.null(spec$moments)) return(NULL)
  words <- txt("check")
  of <- function(values) fields[fields$values == values, , drop = FALSE]
  cells <- with_quantities(spec$cells, of("per_condition"))
  terms <- with_quantities(spec$terms, of("per_term"))
  models <- with_quantities(model_block(spec$terms), of("per_model"))
  div(
    class = "form-block complementary-block",
    tags$h6(label_with_help(words$complementary_title,
                            words$complementary_help)),
    p(class = "text-muted small", words$complementary_intro),
    if (!is.null(spec$moments)) moments_block(ns, spec, shape, value_for),
    single_block(ns, of("one")$quantity, value_for, heading = NULL,
                 notes = complementary_notes(of("one"))),
    if (!is.null(cells)) {
      cells_block(ns, cells, shape, value_for, heading = NULL)
    },
    if (!is.null(terms)) {
      terms_block(ns, terms, shape, value_for, heading = NULL,
                  typed_names = FALSE)
    },
    if (!is.null(models)) {
      terms_block(ns, models, list(terms = length(models$names)), value_for,
                  heading = NULL)
    },
    complementary_note_list(fields[fields$values != "one", , drop = FALSE])
  )
}

# A form block with only the given quantities, or NULL when there are none.
with_quantities <- function(block, fields) {
  if (is.null(block) || nrow(fields) == 0L) return(NULL)
  block$quantities <- fields$quantity
  block
}

# The regressions of a mediation, which a model-level number belongs to: the
# fixed paths a, b, c (as in tests.yml). NULL for a test without them.
model_block <- function(terms) {
  if (is.null(terms$model_names)) return(NULL)
  list(names = terms$model_names, labels = terms$model_labels,
       fixed_names = TRUE)
}

# What each complementary quantity adds, by quantity: reprokit's reason for an
# addition, the app's short note for a conventional extra.
complementary_notes <- function(fields) {
  notes <- vapply(seq_len(nrow(fields)), function(i) {
    note <- fields$note[[i]]
    if (is.na(note)) {
      return(txt("check", "complementary_notes", fields$quantity[[i]]))
    }
    paste0(toupper(substr(note, 1L, 1L)), substring(note, 2L))
  }, character(1))
  stats::setNames(notes, fields$quantity)
}

# The notes of the quantities drawn as tables, one line each.
complementary_note_list <- function(fields) {
  if (nrow(fields) == 0L) return(NULL)
  notes <- complementary_notes(fields)
  tags$ul(
    class = "field-notes text-muted small",
    lapply(names(notes), function(q) {
      tags$li(tags$b(quantity_label(q)), ": ", notes[[q]])
    })
  )
}

# The regression family's descriptives ------------------------------------------

# The variables of the table and the grid, in order: label, and whether the
# row may be left out (the product term of a moderation). The predictors come
# first, the outcome last. `kind` is moments$kind in text/tests.yml.
moment_slots <- function(kind, shape) {
  words <- txt("check", "moments", "variables")
  slot <- function(label, optional = FALSE) {
    list(label = label, optional = optional)
  }
  switch(
    kind,
    regression = {
      count <- shape$terms
      predictors <- if (count == 1L) {
        list(slot(words$predictor))
      } else {
        lapply(seq_len(count), \(j) slot(fill_in(words$predictor_n, j = j)))
      }
      c(predictors, list(slot(words$outcome)))
    },
    moderation = list(slot(words$x), slot(words$z),
                      slot(words$product, optional = TRUE),
                      slot(words$outcome)),
    mediation = list(slot(words$mediation_x), slot(words$mediation_m),
                     slot(words$mediation_y))
  )
}

# A box whose label is for screen readers only: the table headers show the
# same words to everyone else.
moment_field <- function(ns, id, value, label) {
  textInput(ns(id), tags$span(class = "visually-hidden", label), value = value,
            width = "100%")
}

moments_block <- function(ns, spec, shape, value_for) {
  words <- txt("check", "moments")
  slots <- moment_slots(spec$moments$kind, shape)
  count <- length(slots)
  labels <- vapply(slots, \(s) s$label, character(1))
  stat_rows <- lapply(seq_len(count), function(i) {
    tags$tr(
      tags$th(scope = "row", labels[[i]]),
      lapply(c("m", "sd"), function(q) {
        id <- paste0("mom_", q, "_", i)
        tags$td(moment_field(
          ns, id, value_for(id, \(f) NULL),
          fill_in(words[[paste0("label_", q)]], variable = labels[[i]])
        ))
      })
    )
  })
  grid_rows <- lapply(seq(2L, count), function(i) {
    tags$tr(
      tags$th(scope = "row", labels[[i]]),
      lapply(seq_len(count - 1L), function(j) {
        if (j >= i) return(tags$td(class = "grid-skip"))
        id <- paste0("mom_r_", i, "_", j)
        tags$td(moment_field(
          ns, id, value_for(id, \(f) NULL),
          fill_in(words$label_r, row = labels[[i]], column = labels[[j]])
        ))
      })
    )
  })
  div(
    class = "form-block moments-block",
    tags$h6(label_with_help(words$variables_title, words$variables_help)),
    div(
      class = "table-responsive",
      tags$table(
        class = "table table-sm align-middle entry-table",
        tags$thead(tags$tr(
          tags$th(scope = "col", words$variable_column),
          tags$th(scope = "col", label_with_help(quantity_label("m"),
                                                 quantity_help("m"))),
          tags$th(scope = "col", label_with_help(quantity_label("sd"),
                                                 quantity_help("sd")))
        )),
        tags$tbody(stat_rows)
      )
    ),
    tags$h6(label_with_help(words$grid_title, words$grid_help)),
    div(
      class = "table-responsive",
      tags$table(
        class = "table table-sm align-middle entry-table correlation-grid",
        tags$caption(class = "visually-hidden", words$grid_title),
        tags$thead(tags$tr(
          tags$th(scope = "col", ""),
          lapply(labels[-count], \(label) tags$th(scope = "col", label))
        )),
        tags$tbody(grid_rows)
      )
    ),
    p(class = "field-note text-muted small",
      words[[paste0("note_", spec$moments$kind)]])
  )
}

shape_inputs <- function(ns, spec, shape) {
  one <- function(id, size, label) {
    if (length(unlist(size)) != 3L) return(NULL)
    selectInput(ns(id), label, choices = size_range(size),
                selected = shape[[sub("shape_", "", id)]], width = "100%")
  }
  is_counts <- identical(unlist(spec$matrix$quantities), "n") ||
    isTRUE(spec$cells$counts)
  inputs <- list(
    one("shape_cells", spec$cells$count,
        txt("check", "shape", if (is_counts) "categories" else "groups")),
    one("shape_rows", spec$matrix$rows,
        txt("check", "shape", if (is_counts) "table_rows" else "rows")),
    one("shape_cols", spec$matrix$cols,
        txt("check", "shape", if (is_counts) "table_cols" else "cols")),
    one("shape_terms", spec$terms$count, txt("check", "shape", "terms"))
  )
  inputs <- Filter(Negate(is.null), inputs)
  if (length(inputs) == 0L) return(NULL)
  do.call(layout_column_wrap, c(list(width = "14rem"), inputs))
}

cell_names <- function(block, count) {
  names <- unlist(block$names)
  if (length(names) == 1L && count > 1L) {
    return(paste(names, seq_len(count)))
  }
  rep_len(names, count)
}

field <- function(ns, id, value, label = NULL) {
  textInput(ns(id), label, value = value, width = "100%")
}

quantity_header <- function(q) {
  tags$th(label_with_help(quantity_label(q), quantity_help(q)))
}

# `heading` is the key of the block's title in the text, or NULL for none.
cells_block <- function(ns, block, shape, value_for,
                        heading = if (shape$cells > 1L) "cells_title" else "cells_title_one") {
  k <- shape$cells
  quantities <- unlist(block$quantities)
  div(
    class = "form-block",
    if (!is.null(heading)) tags$h6(txt("check", heading)),
    div(
      class = "table-responsive",
      tags$table(
        class = "table table-sm align-middle entry-table",
        tags$thead(tags$tr(tags$th(""), lapply(cell_names(block, k), tags$th))),
        tags$tbody(lapply(quantities, function(q) {
          tags$tr(
            quantity_header(q),
            lapply(seq_len(k), function(i) {
              id <- paste0("cell_", q, "_", i)
              start <- value_for(id, \(f) nth(f$reported[[q]], i))
              tags$td(field(ns, id, start))
            })
          )
        }))
      )
    )
  )
}

matrix_block <- function(ns, block, shape, value_for) {
  rows <- seq_len(shape$rows)
  cols <- seq_len(shape$cols)
  row_label <- block$row_label %||% "Row "
  col_label <- block$col_label %||% "Column "
  grids <- lapply(unlist(block$quantities), function(q) {
    div(
      class = "form-block",
      tags$h6(label_with_help(quantity_label(q), quantity_help(q))),
      tags$table(
        class = "table table-sm align-middle entry-table",
        tags$thead(tags$tr(
          tags$th(""),
          lapply(cols, \(j) tags$th(paste0(col_label, j)))
        )),
        tags$tbody(lapply(rows, function(i) {
          tags$tr(
            tags$th(paste0(row_label, i)),
            lapply(cols, function(j) {
              id <- paste0("mat_", q, "_", i, "_", j)
              start <- value_for(id, \(f) cell_of(f$reported[[q]], i, j))
              tags$td(field(ns, id, start))
            })
          )
        }))
      )
    )
  })
  do.call(layout_column_wrap, c(list(width = "15rem"), grids))
}

# With `typed_names` the names are boxes (the ones the user fills in); without,
# the rows only say which coefficient they belong to, by position.
terms_block <- function(ns, block, shape, value_for, heading = "terms_title",
                        typed_names = TRUE) {
  quantities <- unlist(block$quantities)
  count <- shape$terms
  defaults <- rep_len(unlist(block$names), count)
  labels <- unlist(block$labels) %||% defaults
  fixed <- isTRUE(block$fixed_names)
  div(
    class = "form-block",
    if (!is.null(heading)) tags$h6(txt("check", heading)),
    div(
      class = "table-responsive",
      tags$table(
        class = "table table-sm align-middle entry-table",
        tags$thead(tags$tr(
          tags$th(txt("check", "term_name")),
          lapply(quantities, quantity_header)
        )),
        tags$tbody(lapply(seq_len(count), function(j) {
          name_id <- paste0("term_name_", j)
          name_cell <- if (fixed) {
            tags$th(labels[[j]])
          } else if (!typed_names) {
            tags$th(fill_in(txt("check", "term_n"), j = j))
          } else {
            tags$td(field(
              ns, name_id,
              value_for(name_id, \(f) nth(term_names(f$reported), j),
                        default = defaults[[j]])
            ))
          }
          tags$tr(
            name_cell,
            lapply(quantities, function(q) {
              id <- paste0("term_", q, "_", j)
              start <- value_for(id, function(f) {
                term_value(f$reported[[q]], defaults[[j]], j, fixed)
              })
              tags$td(field(ns, id, start))
            })
          )
        }))
      )
    )
  )
}

# `notes` (named by quantity) puts a line of explanation under a box.
single_block <- function(ns, quantities, value_for,
                         heading = "results_title", notes = NULL) {
  if (length(quantities) == 0L) return(NULL)
  fields <- lapply(quantities, function(q) {
    id <- paste0("num_", q)
    div(
      field(
        ns, id, value_for(id, \(f) f$reported[[q]]),
        label = label_with_help(quantity_label(q), quantity_help(q))
      ),
      if (!is.null(notes[[q]])) p(class = "field-note text-muted small", notes[[q]])
    )
  })
  div(
    class = "form-block",
    if (!is.null(heading)) tags$h6(txt("check", heading)),
    do.call(layout_column_wrap, c(list(width = "10rem"), fields))
  )
}

args_block <- function(ns, args, value_for) {
  inputs <- lapply(args, function(arg) {
    switch(
      arg,
      mu = numericInput(
        ns("arg_mu"),
        label_with_help(txt("check", "mu_label"), txt("check", "mu_help")),
        value = value_for("arg_mu", \(f) f$args$mu, default = 0)
      ),
      k = numericInput(
        ns("arg_k"),
        label_with_help(txt("check", "k_label"), txt("check", "k_help")),
        value = value_for("arg_k", \(f) f$args$k, default = NA),
        min = 1, step = 1
      ),
      effect = selectInput(
        ns("arg_effect"),
        label_with_help(txt("check", "effect_label"),
                        txt("check", "effect_help")),
        choices = invert(txt("check", "effect_choices")),
        selected = value_for("arg_effect", \(f) f$args$effect, default = "A")
      )
    )
  })
  if (length(inputs) == 0L) return(NULL)
  do.call(layout_column_wrap, c(list(width = "16rem"), inputs))
}

# Small helpers ----------------------------------------------------------------

nth <- function(x, i) if (length(x) >= i) unname(x)[[i]]

cell_of <- function(x, i, j) {
  if (is.matrix(x) && i <= nrow(x) && j <= ncol(x)) x[i, j]
}

term_names <- function(reported) {
  named <- Filter(\(x) !is.null(names(x)), reported)
  if (length(named) > 0L) names(named[[1L]])
}

# A coefficient's value: by name for fixed paths (a, b, c, c_prime), by
# position otherwise.
term_value <- function(x, name, j, fixed) {
  if (fixed) return(if (name %in% names(x)) x[[name]])
  nth(x, j)
}

# Collecting -------------------------------------------------------------------

# The form's inputs as check_reported() arguments: list(reported, args,
# problem). `problem` is a sentence the user can act on, or NULL.
collect_form <- function(input, spec, shape, test = "") {
  reported <- list()
  args <- list()
  problem <- function(text) list(reported = NULL, args = NULL, problem = text)
  value <- function(id) trimws(input[[id]] %||% "")
  # The complementary boxes are read like the main ones, by how many values
  # each quantity takes.
  more <- complementary_fields(test)
  of <- function(values) more$quantity[more$values == values]
  cell_quantities <- c(unlist(spec$cells$quantities), of("per_condition"))

  for (q in cell_quantities) {
    values <- vapply(seq_len(shape$cells),
                     \(i) value(paste0("cell_", q, "_", i)), character(1))
    if (!any(nzchar(values))) next
    if (!all(nzchar(values))) {
      return(problem(fill_in(txt("check", "need_all_cells"),
                             label = quantity_label(q))))
    }
    if (q == "p0") {
      args$p0 <- suppressWarnings(as.numeric(values))
    } else {
      reported[[q]] <- values
    }
  }

  for (q in unlist(spec$matrix$quantities)) {
    ids <- outer(seq_len(shape$rows), seq_len(shape$cols),
                 \(i, j) paste0("mat_", q, "_", i, "_", j))
    values <- matrix(vapply(ids, value, character(1)), nrow = shape$rows)
    if (!any(nzchar(values))) next
    if (!all(nzchar(values))) {
      return(problem(fill_in(txt("check", "need_all_cells"),
                             label = quantity_label(q))))
    }
    reported[[q]] <- values
  }

  if (!is.null(spec$terms)) {
    count <- shape$terms
    fixed <- isTRUE(spec$terms$fixed_names)
    names <- if (fixed) {
      unlist(spec$terms$names)[seq_len(count)]
    } else {
      vapply(seq_len(count), \(j) value(paste0("term_name_", j)), character(1))
    }
    for (q in c(unlist(spec$terms$quantities), of("per_term"))) {
      found <- collect_named(value, q, names)
      if (anyNA(found)) return(problem(txt("check", "need_term_names")))
      reported[[q]] <- found
    }
  }
  for (q in of("per_model")) {
    reported[[q]] <- collect_named(value, q, unlist(spec$terms$model_names))
  }

  if (!is.null(spec$moments)) {
    moments <- collect_moments(value, spec, shape)
    if (!is.null(moments$problem)) return(problem(moments$problem))
    reported[names(moments$reported)] <- moments$reported
  }

  for (q in c(unlist(spec$single), of("one"))) {
    if (nzchar(value(paste0("num_", q)))) {
      reported[[q]] <- value(paste0("num_", q))
    }
  }

  for (arg in unlist(spec$args)) {
    raw <- input[[paste0("arg_", arg)]]
    if (arg == "mu") args$mu <- if (isTRUE(is.finite(raw))) raw else 0
    if (arg == "k" && isTRUE(is.finite(raw))) args$k <- as.integer(raw)
    if (arg == "effect") args$effect <- raw %||% "A"
  }

  if ("p0" %in% cell_quantities && !is.null(reported$n)) {
    args$dims <- length(reported$n)
  }

  list(reported = reported, args = args, problem = NULL)
}

# The descriptives of a regression, mediation or moderation as check_reported()
# takes them: `m` and `sd` named by variable (the outcome tagged "(outcome)", a
# mediation's variables "(X)", "(M)", "(Y)"), and `r` as a named matrix (the
# lower triangle is read), or the single number of a simple regression. The
# predictors are named as in the coefficients table, by position. A
# moderation's product term is left out when its row is empty. Returns
# list(reported, problem).
collect_moments <- function(value, spec, shape) {
  kind <- spec$moments$kind
  slots <- moment_slots(kind, shape)
  count <- length(slots)
  cell <- function(q, i) value(paste0("mom_", q, "_", i))
  r_cell <- function(i, j) value(paste0("mom_r_", i, "_", j))
  # Every correlation cell the variable i takes part in.
  pairs <- function(i) {
    others <- setdiff(seq_len(count), i)
    vapply(others, \(k) r_cell(max(i, k), min(i, k)), character(1))
  }
  left_out <- Filter(function(i) {
    slots[[i]]$optional &&
      !any(nzchar(c(cell("m", i), cell("sd", i), pairs(i))))
  }, seq_len(count))
  used <- setdiff(seq_len(count), left_out)
  m <- vapply(used, \(i) cell("m", i), character(1))
  sd <- vapply(used, \(i) cell("sd", i), character(1))
  at <- cbind(row = rep(used, times = length(used)),
              col = rep(used, each = length(used)))
  at <- at[at[, "row"] > at[, "col"], , drop = FALSE]
  r <- vapply(seq_len(nrow(at)), \(k) r_cell(at[k, "row"], at[k, "col"]),
              character(1))
  if (!any(nzchar(c(m, sd, r)))) return(list(reported = list()))
  for (q in c("m", "sd")) {
    values <- list(m = m, sd = sd)[[q]]
    if (any(nzchar(values)) && !all(nzchar(values))) {
      return(list(problem = fill_in(txt("check", "moments", "need_every"),
                                    label = quantity_label(q))))
    }
  }
  typed <- vapply(seq_len(max(shape$terms, 1L)),
                  \(j) value(paste0("term_name_", j)), character(1))
  nm <- if (kind == "mediation") {
    c("x (X)", "m (M)", "y (Y)")
  } else {
    c(typed[used[used < count]],
      paste0(txt("check", "moments", "outcome_name"), " (outcome)"))
  }
  if (anyNA(nm) || !all(nzchar(nm))) {
    return(list(problem = txt("check", "need_term_names")))
  }
  reported <- list()
  if (all(nzchar(m))) reported$m <- stats::setNames(m, nm)
  if (all(nzchar(sd))) reported$sd <- stats::setNames(sd, nm)
  if (length(used) == 2L) {
    if (nzchar(r)) reported$r <- r
  } else if (any(nzchar(r))) {
    grid <- matrix("", length(used), length(used), dimnames = list(nm, nm))
    diag(grid) <- "1"
    for (k in seq_len(nrow(at))) {
      grid[match(at[k, "row"], used), match(at[k, "col"], used)] <- r[[k]]
    }
    reported$r <- grid
  }
  list(reported = reported)
}

# One quantity's values over named rows (coefficients, paths): the typed ones
# as a named vector, NULL when none was typed, NA when a value has no name.
collect_named <- function(value, q, names) {
  values <- vapply(seq_along(names),
                   \(j) value(paste0("term_", q, "_", j)), character(1))
  if (!any(nzchar(values))) return(NULL)
  if (!all(nzchar(names[nzchar(values)]))) return(NA)
  stats::setNames(values, names)[nzchar(values)]
}

# A practice example from YAML (text/examples.yml, practice/*.yml) in the
# form check_reported() takes: a list of rows becomes a matrix, a mapping a
# named vector (a square matrix `r` takes the names of `m`).
parse_reported <- function(raw) {
  out <- lapply(raw, function(value) {
    if (is.list(value) && is.null(names(value))) {
      return(do.call(rbind, lapply(value, unlist)))
    }
    unlist(value)
  })
  # A correlation matrix of the regression family has the variables of `m`
  # (in the same order) for its rows and columns.
  r <- out$r
  if (is.matrix(r) && is.null(dimnames(r)) && length(names(out$m)) == nrow(r) &&
        nrow(r) == ncol(r)) {
    dimnames(r) <- list(names(out$m), names(out$m))
    out$r <- r
  }
  out
}
