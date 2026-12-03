# The test catalogue (text/tests.yml) and the small translations between the
# app and reprokit: menus, formulas, labels. Nothing here computes a
# statistic; the formula is built from the column names the user picks.

test_entry <- function(id) {
  entry <- app_store$tests[[id]]
  if (is.null(entry)) stop("Unknown test: ", id, call. = FALSE)
  entry
}

# The test ids offered in a direction ("share" or "check"), in menu order.
test_ids <- function(direction) {
  ids <- names(app_store$tests)
  ids[vapply(ids, \(id) !is.null(test_entry(id)[[direction]]), logical(1))]
}

# Choices for a drop-down menu, grouped (Compare means, Relationships,
# Counts): the test's name first, then in brackets what it is for.
test_choices <- function(direction) {
  ids <- test_ids(direction)
  groups <- vapply(ids, \(id) test_entry(id)$group, character(1))
  menus <- vapply(ids, \(id) test_entry(id)$menu, character(1))
  lapply(split(ids, factor(groups, unique(groups))), \(group_ids) {
    stats::setNames(as.list(group_ids), menus[group_ids])
  })
}

# Formulas ---------------------------------------------------------------------

# reprokit's formula for a share test, with backticks so any column name
# works: "{outcome} ~ {group}" becomes `score` ~ `condition`.
share_formula <- function(id, cols) {
  text <- test_entry(id)$share$formula
  # A column role left out (an optional predictor) leaves its term out.
  for (role in setdiff(names(test_entry(id)$share$columns), names(cols))) {
    text <- sub(paste0(" + {", role, "}"), "", text, fixed = TRUE)
  }
  for (role in names(cols)) {
    text <- gsub(
      paste0("{", role, "}"),
      paste0("`", cols[[role]], "`"),
      text,
      fixed = TRUE
    )
  }
  stats::as.formula(text, env = globalenv())
}

# The model for a regression test (share$fit "lm"): stats::lm() on the picked
# columns, which sufficient_stats() takes as it takes a model saved from R.
# The fit, or the error object when lm() cannot fit the data.
fit_share_model <- function(formula, data) {
  tryCatch(stats::lm(formula, data = data), error = identity)
}

# Input problems the user can fix, in plain words (NULL when fine). These
# check the shape of the input, not statistics.
column_problem <- function(id, data, cols) {
  if (!all(cols %in% names(data))) {
    return("Pick the columns again: the data have changed.")
  }
  if (anyDuplicated(cols)) {
    return("Pick a different column for each role.")
  }
  if (id == "independent") {
    groups <- length(unique(stats::na.omit(data[[cols[["group"]]]])))
    if (groups != 2L) {
      return(paste0(
        "The group column has ", groups, " groups; this test needs exactly ",
        "2. For 3 or more groups, choose the one-way ANOVA."
      ))
    }
  }
  NULL
}

# The columns a role can use: any column for a grouping role, numeric
# columns otherwise.
column_choices <- function(data, type) {
  if (type == "group") return(names(data))
  names(data)[vapply(data, is.numeric, logical(1))]
}

# A first guess for a column role: the first factor or text column for a
# grouping role, otherwise the first numeric column not picked yet.
default_column <- function(data, type, taken = character()) {
  choices <- column_choices(data, type)
  if (type == "group") {
    levels <- vapply(data[choices], \(x) length(unique(stats::na.omit(x))),
                     integer(1))
    is_group <- levels >= 2L & levels <= 10L
    choices <- c(choices[is_group], choices[!is_group])
  }
  free <- setdiff(choices, taken)
  if (length(free) == 0L) choices[1L] else free[1L]
}

# Labels -----------------------------------------------------------------------

quantity_label <- function(q) {
  vapply(q, function(x) {
    base <- sub(":.*$", "", x)
    term <- if (grepl(":", x, fixed = TRUE)) sub("^[^:]+:", "", x)
    # A correlation's pair, "x|(response)", reads "x and outcome".
    term <- gsub("|", " and ", gsub("(response)", "outcome", term, fixed = TRUE),
                 fixed = TRUE)
    label <- app_store$text$quantities[[base]]$label %||% base
    if (is.null(term)) label else paste0(label, ", ", term)
  }, character(1), USE.NAMES = FALSE)
}

quantity_help <- function(q) {
  app_store$text$quantities[[q]]$help %||% ""
}

# Readable labels for variant codes: the app's own (tails, levels, test
# versions), then reprokit's conventions() labels, then the code itself.
variant_label <- function(codes) {
  own <- unlist(app_store$text$variant_labels)
  package <- reprokit::conventions()
  package <- stats::setNames(package$label, package$code)
  vapply(codes, function(code) {
    if (code %in% names(own)) return(own[[code]])
    if (code %in% names(package)) return(package[[code]])
    code
  }, character(1), USE.NAMES = FALSE)
}

# The conventions a handler accepts, as choices for a drop-down menu.
# With `default_label` (the word for "reprokit's default") and a code that
# reprokit marks as the default, the menu starts with an entry for that code
# whose value is "" (the author declared nothing, so the appendix says the
# default was reprokit's, ADR 0025), followed by every code as an explicit
# declaration. Without it the labels stay as they are.
convention_choices <- function(handler, choice = "convention",
                               default_label = NULL) {
  rows <- reprokit::conventions(handler)
  rows <- rows[rows$choice == choice, , drop = FALSE]
  choices <- stats::setNames(rows$code, rows$label)
  if (!is.null(default_label) && any(rows$default)) {
    label <- paste0(rows$label[rows$default], " (", default_label, ")")
    choices <- c(stats::setNames("", label), choices)
  }
  choices
}

# The code reprokit marks as the default for a choice, or "" when it marks none.
# (The menu's preselected entry is "": "not declared", see convention_choices.)
convention_default <- function(handler, choice = "convention") {
  rows <- reprokit::conventions(handler)
  rows <- rows[rows$choice == choice & rows$default, , drop = FALSE]
  if (nrow(rows) == 1L) rows$code else ""
}

# "p_from_t:wt; t_from_b_se:wt (needs se)" in words: one relation per part,
# its coefficient (after ":") in brackets, any remark kept as reprokit wrote
# it. A relation the app has no words for is shown with its code spelled out.
checked_with_words <- function(text) {
  if (is.na(text) || !nzchar(text)) return("\u2014")
  parts <- strsplit(text, "; ", fixed = TRUE)[[1L]]
  paste(vapply(parts, relation_words, character(1), USE.NAMES = FALSE),
        collapse = "; ")
}

# A relation that runs through other relations reads "p_from_t (via t_from_descriptives)":
# "p from t and df, with t from n, M and SD". The words of a relation that recomputes a
# number ("t recomputed from n, M and SD") drop "recomputed" there.
relation_words <- function(part) {
  code <- sub(" .*$", "", part)
  remark <- substring(part, nchar(code) + 1L)
  name <- sub(":.*$", "", code)
  term <- if (grepl(":", code, fixed = TRUE)) {
    paste0(" (", sub("^[^:]+:", "", code), ")")
  }
  label <- relation_label(name)
  via <- regmatches(remark, regexec("^ \\(via (.*)\\)$", remark))[[1L]]
  if (length(via) == 2L) {
    chain <- strsplit(via[[2L]], ", ", fixed = TRUE)[[1L]]
    chain <- vapply(chain, function(link) {
      sub(" recomputed from ", " from ", relation_label(sub(":.*$", "", link)), fixed = TRUE)
    }, character(1), USE.NAMES = FALSE)
    return(paste0(label, term, ", ", txt("check", "with"), " ",
                  join_words(chain, txt("check", "and"))))
  }
  paste0(label, term, remark)
}

relation_label <- function(name) {
  app_store$text$relations[[name]] %||% gsub("_", " ", name)
}

# "a, b and c".
join_words <- function(x, and = "and") {
  if (length(x) < 2L) return(paste(x, collapse = ""))
  paste0(paste(x[-length(x)], collapse = ", "), " ", and, " ", x[[length(x)]])
}

# The coverage-table row of a test, found by its label (coverage_table() has
# no handler column).
coverage_row <- function(id) {
  table <- reprokit::coverage_table()
  row <- table[table$test == test_entry(id)$coverage, , drop = FALSE]
  if (nrow(row) == 0L) NULL else row
}
