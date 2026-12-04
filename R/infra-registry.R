# Registry of model handlers. Adding a model = adding a handler.
# The README coverage table is generated from this registry (coverage_table()),
# so documentation and code cannot contradict each other.

.registry <- new.env(parent = emptyenv())

#' Register a model handler
#'
#' @param name Unique id, e.g. `"t_independent"`.
#' @param family,analysis Labels for the coverage table: the group the test belongs to
#'   (as in the app's menus, e.g. "Compare means") and the analysis.
#' @param verdict `"summaries_insufficient"`, or `"apa_suffices"` for a handler that can
#'   reproduce the analysis exactly from summaries. The stored verdict of the latter is computed
#'   from `additions`: `apa_suffices` when every addition is covered by an exact identity,
#'   `apa_plus_suffices` otherwise.
#' @param additions Named list, quantity name to an `addition()`: each quantity of `sufficient`
#'   beyond the APA set, with why it is needed and, when the APA numbers determine it by an
#'   exact identity at printed precision, that identity (`covered`). With a `design`, the
#'   names must be exactly `setdiff(sufficient, apa)`. `NULL` for none.
#' @param needs What must be stored, in words.
#' @param catch Pitfalls, in words (`NA` if none).
#' @param lost Character vector: what readers lose compared with raw data.
#' @param matches `function(x, ...)` returning `TRUE` if this handler handles
#'   `x`. It receives the same `...` as [sufficient_stats()], so a formula can be matched
#'   on the declared `test`.
#' @param triage `function(x, ..., threshold)` returning a list with `verdict`
#'   and `reason`; `NULL` means "always `verdict`". A `apa_suffices`
#'   verdict is then still checked against `disclosure`, so that summaries of tiny
#'   groups do not count as sufficient.
#' @param summarise `function(x, ...)` returning `list(stats = , meta = )`: the
#'   sufficient statistics at full precision. `meta$n` must be the total sample
#'   size (used by the general minimum-n check). It may also return
#'   `check`, information for `disclosure` only, which is not stored.
#'   `NULL` for triage-only handlers.
#' @param reproduce `function(s)` returning the named numeric vector that
#'   `reported` returns, computed from `s` (made by [sufficient_stats()]) alone.
#' @param reported `function(x, ...)` returning a named numeric vector of what
#'   a paper reports, computed from the raw data with base R. Required for
#'   `apa_suffices` handlers: it is the reference in the round-trip test.
#' @param disclosure `function(summary, threshold)`, where `summary` is what `summarise` returns
#'   (`list(stats = , meta = , check = )`), returning
#'   `list(passed = , checked = , problems = )`. A risk reduction, never a
#'   guarantee.
#' @param choices Character vector of the choices the author must declare that
#'   no relation varies over (SS type, centering, contrasts), or `NULL`. The
#'   variant kinds of the relations (test, tail, level, convention) are added
#'   by `handler_choices()`.
#' @param not_checkable Named character vector, quantity name to reason, for
#'   each APA quantity the relations cannot reach from `sufficient`, or `NULL`.
#'   A test fails when an unreached quantity has no reason.
#' @param formula_tests Character vector of `test =` values this handler
#'   accepts with a formula (e.g. `c("student", "welch")`), or `NULL`. Used to
#'   tell users which tests exist when no handler matches.
#' @param example `function()` returning `list(x = , args = list(...))`, an
#'   input this handler supports. Required for `apa_suffices` handlers.
#' @param design An `apa_design()`: which quantity is the test statistic, which
#'   the effect size, and how many conditions have their own n, M and SD. The
#'   quantities APA style asks a paper to report (`apa`) are built from it by
#'   one rule, `apa_quantities()`; a handler cannot list them by hand. `NULL`
#'   for handlers that do not check.
#' @param sufficient Character vector of the quantities that suffice to
#'   reproduce the analysis (names from `quantity_names()`), or `NULL`.
#' @param relations List of `relation()`s between quantities, used by
#'   `check_reported()`, or `NULL`. A handler whose relations depend on the test
#'   value `mu`, or on the table shape `dims` and the H0 proportions `p0`, passes a
#'   function of those test arguments instead (each with a default), returning
#'   that list; the registry keeps the list at the defaults and the function
#'   (`relations_at`), and `check_reported()` builds the relations at check time.
#' @param test_args Character vector of the test arguments the handler's
#'   `relations` function takes (`"mu"`, `"dims"`, `"p0"`, `"effect"`, `"balanced"`),
#'   or `NULL` for the names of its formals. Each is a plain number or numeric
#'   vector, except `effect` (a string) and `balanced` (TRUE or FALSE, set by
#'   `check_reported()` from the reported n); a test argument the handler does not
#'   declare is an error (`relations_at()`).
#' @param domains Named list of quantity domains that replace the default
#'   `quantity_domain()` for this handler (`n = c(0, Inf)` for counts that may
#'   be 0), or `NULL`.
#' @param fractional Named list: a count-like quantity (`df`) to the variants of this
#'   handler under which it can be non-integer (`list(df = "welch")`). Under those variants,
#'   or when no variant is fixed, a reported value of it without decimals is a number
#'   rounded to a whole unit, not an exact count. `NULL` when every count is exact.
#' @param labels Named character vector, quantity name to the words the coverage
#'   table and the appendix use for it (`n = "the contingency table"`), or `NULL`.
#' @param appendix_table `function(s, digits)` returning the markdown lines of the
#'   counts table that replaces the n, M and SD table in block A of the
#'   appendix, or `NULL`.
#' @param appendix_effects `function(s, answers, digits)` returning the markdown
#'   lines that replace the single result table of block A (a design with several
#'   effects, each with its own F), or `NULL`. `answers` is the author's answer per
#'   kind of variant, as `appendix()` has it.
#' @param per_cell Character vector of the quantities that have one value per
#'   condition (`cells` of them), or `NULL` for the default, `m` and `sd`. A
#'   handler whose n differs between conditions (independent groups) adds `n`.
#' @param extras Named list, quantity name to an `appendix_extra()`: the cross-complete
#'   quantities beyond the APA set that the stored summaries determine, which
#'   `appendix(extra = )` can add and the coverage table lists. Their names also count as
#'   applicable quantities of the test.
#' @param coverage Named character vector overriding the generated text of the
#'   `sufficient`, `missing` or `checkable` column of the coverage table, or `NULL`.
#'   Only for a row whose generated wording would differ from the plan's (a
#'   mediation row with named paths); the content still comes from the registry.
#' @param missing_why Named character vector overriding the shared reason (see
#'   `missing_reasons()`) why a quantity is missing from the APA set, for this handler
#'   only (appendix block B and the coverage table), or `NULL`.
#' @param fallback `TRUE` for a general handler that only handles what no specific
#'   handler matches (the general `lm`). `find_handler()` tries the other handlers
#'   first, so a narrow handler wins whatever the alphabetical order of the names.
#' @return `name`, invisibly.
#' @keywords internal
#' @noRd
register_handler <- function(name, family, analysis, verdict, needs, catch = NA_character_,
                             lost, matches, triage = NULL, summarise = NULL, reproduce = NULL,
                             reported = NULL, disclosure = NULL, choices = NULL,
                             formula_tests = NULL, example = NULL, design = NULL,
                             sufficient = NULL, relations = NULL, per_cell = NULL,
                             not_checkable = NULL, test_args = NULL, domains = NULL,
                             labels = NULL, appendix_table = NULL, appendix_effects = NULL,
                             fallback = FALSE, coverage = NULL, missing_why = NULL,
                             fractional = NULL, extras = NULL, additions = NULL,
                             moment_variables = NULL) {
  check_verdict(verdict)
  exact <- verdict_suffices(verdict)
  relations_at <- NULL
  if (is.function(relations)) {
    relations_at <- relations
    if (is.null(test_args)) test_args <- names(formals(relations_at))
    # With `moment_variables`, the default relations include the ones from the moments of
    # those variables (regression-moments.R), so that what they reach is registered.
    relations <- if (is.null(moment_variables)) {
      relations_at()
    } else {
      relations_at(variables = moment_variables)
    }
  }
  stopifnot(
    is.character(name), length(name) == 1L, nzchar(name),
    is.character(lost), length(lost) >= 1L, !anyNA(lost), all(nzchar(trimws(lost))),
    is.function(matches),
    is.null(triage) || is.function(triage),
    is.null(summarise) || is.function(summarise),
    is.null(reproduce) || is.function(reproduce),
    is.null(reported) || is.function(reported),
    is.null(disclosure) || is.function(disclosure),
    is.null(choices) || is.character(choices),
    is.null(not_checkable) || (is.character(not_checkable) && !is.null(names(not_checkable)) &&
                                 all(nzchar(names(not_checkable)))),
    is.null(formula_tests) || is.character(formula_tests),
    is.null(example) || is.function(example),
    is.null(design) || is_apa_design(design),
    is.null(sufficient) || is.character(sufficient),
    is.null(relations) || (is.list(relations) && all(vapply(relations, is_relation, logical(1)))),
    is.null(per_cell) || is.character(per_cell),
    is.null(test_args) || (is.character(test_args) && all(test_args %in% test_arg_names())),
    is.null(domains) || (is.list(domains) && !is.null(names(domains)) &&
                           all(vapply(domains, function(d) is.numeric(d) && length(d) == 2L,
                                      logical(1)))),
    is.null(fractional) || (is.list(fractional) && !is.null(names(fractional)) &&
                              all(vapply(fractional, is.character, logical(1)))),
    is.null(labels) || (is.character(labels) && !is.null(names(labels))),
    is.null(appendix_table) || is.function(appendix_table),
    is.null(appendix_effects) || is.function(appendix_effects),
    is.null(extras) || (is.list(extras) && (length(extras) == 0L || !is.null(names(extras))) &&
                          all(vapply(extras, is_appendix_extra, logical(1)))),
    is.null(additions) || (is.list(additions) && !is.null(names(additions)) &&
                             all(vapply(additions, function(a) is.list(a) && !is.null(a$why),
                                        logical(1)))),
    is.null(missing_why) || (is.character(missing_why) && !is.null(names(missing_why))),
    is.logical(fallback), length(fallback) == 1L, !is.na(fallback),
    is.null(coverage) || (is.character(coverage) && !is.null(names(coverage)) &&
                            all(names(coverage) %in% c("sufficient", "missing", "checkable")))
  )
  if (length(test_args) > 0L && is.null(relations_at)) {
    stop("Handler '", name, "' declares test arguments but its `relations` is not a function.",
         call. = FALSE)
  }
  if (!is.null(design)) {
    check_quantity_names(c(design$statistic, design$effect_size, design$descriptives,
                           design$extra), "quantity name in `design`", terms = FALSE)
  }
  if (!is.null(sufficient)) check_quantity_names(sufficient, "quantity name in `sufficient`")
  if (!is.null(not_checkable)) {
    check_quantity_names(names(not_checkable), "quantity name in `not_checkable`")
  }
  if (!is.null(extras)) check_quantity_names(names(extras), "quantity name in `extras`")
  if (!is.null(per_cell)) check_quantity_names(per_cell, "quantity name in `per_cell`")
  if (!is.null(domains)) check_quantity_names(names(domains), "quantity name in `domains`")
  if (!is.null(fractional)) check_quantity_names(names(fractional), "quantity name in `fractional`")
  exact_parts <- list(summarise = summarise, reproduce = reproduce, reported = reported,
                      example = example)
  missing_parts <- names(exact_parts)[vapply(exact_parts, is.null, logical(1))]
  if (exact && length(missing_parts) > 0L) {
    stop("Handler '", name, "' claims exact reproduction but has no ",
         paste(missing_parts, collapse = "/"), ".", call. = FALSE)
  }
  apa <- if (is.null(design)) NULL else apa_quantities(design)
  if (!is.null(additions)) {
    check_quantity_names(names(additions), "quantity name in `additions`")
    if (!is.null(design) && !setequal(names(additions), setdiff(sufficient, apa))) {
      stop("Handler '", name, "': `additions` must name exactly the sufficient quantities ",
           "beyond the APA set (", paste(setdiff(sufficient, apa), collapse = ", "), ").",
           call. = FALSE)
    }
  } else if (exact && !is.null(design) && length(setdiff(sufficient, apa)) > 0L) {
    stop("Handler '", name, "' has sufficient quantities beyond the APA set (",
         paste(setdiff(sufficient, apa), collapse = ", "), ") but declares no `additions`.",
         call. = FALSE)
  }
  if (exact) verdict <- tier_from_additions(additions)
  assign(name, list(
    name = name, family = family, analysis = analysis, verdict = verdict, additions = additions,
    needs = needs, catch = catch, lost = lost, matches = matches, triage = triage,
    summarise = summarise, reproduce = reproduce, reported = reported, disclosure = disclosure,
    choices = choices, not_checkable = not_checkable,
    formula_tests = formula_tests, example = example, fallback = fallback,
    design = design, apa = apa,
    cells = design$cells, sufficient = sufficient, relations = relations,
    relations_at = relations_at, test_args = test_args, domains = domains,
    labels = labels, appendix_table = appendix_table, appendix_effects = appendix_effects,
    coverage = coverage, missing_why = missing_why, fractional = fractional, extras = extras,
    per_cell = if (is.null(per_cell)) per_cell_quantities() else per_cell
  ), envir = .registry)
  invisible(name)
}

# What a handler declares about its design: the test statistic, the effect size
# (the same quantity when the statistic is the effect size, as r is for a
# correlation; NULL when APA style asks for none, as for a goodness-of-fit
# chi-squared), `cells`, how many conditions or variables have their own n, M and
# SD (NULL for none; NA for a variable number of groups, as in a one-way ANOVA, where
# the count is read from what a paper reports), and `ci`, whether APA style asks for a
# confidence interval of the effect size (FALSE for eta squared, whose CI is rarely
# reported). The arity of m and sd follows from `cells`. `descriptives` are the
# quantities reported per cell (a chi-squared table reports only n) and `extra`
# further quantities APA asks for after p (N for chi-squared).
# A regression reports numbers per coefficient and for the model (ADR 0020): `terms`
# is the number of coefficients, NULL for none, NA for a variable number (like
# `cells = NA`). A terms design asks for b, SE, the statistic (t), p and, with `ci`,
# the CI of every coefficient, and `model = TRUE` adds the model level: R squared
# (the effect size), F, df1, df2 and the model p. Without `terms` and `model` (all
# the older designs) nothing changes.
apa_design <- function(statistic, effect_size, cells = NULL, ci = TRUE,
                       descriptives = c("n", "m", "sd"), extra = NULL, terms = NULL,
                       model = FALSE) {
  stopifnot(is.character(statistic), length(statistic) == 1L,
            is.null(effect_size) || (is.character(effect_size) && length(effect_size) == 1L),
            is.null(cells) || (is.numeric(cells) && length(cells) == 1L &&
                                 (is.na(cells) || cells >= 1)),
            is.logical(ci), length(ci) == 1L, !is.na(ci),
            is.character(descriptives), length(descriptives) >= 1L,
            is.null(extra) || is.character(extra),
            is.null(terms) || (is.numeric(terms) && length(terms) == 1L &&
                                 (is.na(terms) || terms >= 1)),
            is.logical(model), length(model) == 1L, !is.na(model),
            !isTRUE(model) || !is.null(terms))
  list(statistic = statistic, effect_size = effect_size,
       cells = if (is.null(cells)) NULL else as.integer(cells), ci = ci,
       descriptives = descriptives, extra = extra,
       terms = if (is.null(terms)) NULL else as.integer(terms), model = model)
}

is_apa_design <- function(x) {
  is.list(x) && identical(names(x), c("statistic", "effect_size", "cells", "ci",
                                      "descriptives", "extra", "terms", "model"))
}

# The one rule for what APA style asks a paper to report: the test statistic, its
# degrees of freedom and p, the effect size with its confidence interval, and n,
# M and SD for each condition when the design has them (APA Publication Manual,
# 7th ed.; ADR 0010 decision 1). F has two degrees of freedom; a design without
# `ci` leaves the interval out.
apa_quantities <- function(design) {
  if (!is.null(design$terms)) return(apa_quantities_terms(design))
  df <- if (identical(design$statistic, "f")) c("df1", "df2") else "df"
  unique(c(if (!is.null(design$cells)) design$descriptives,
           design$statistic, df, "p", design$extra, design$effect_size,
           if (isTRUE(design$ci)) c("ci_lower", "ci_upper")))
}

# A regression design (ADR 0020): the per-coefficient numbers (b, SE, the statistic,
# p, the CI), then `extra`, then the model level. The residual df are the model's
# df2 (or, for mediation, follow from n), so no per-coefficient df is asked for.
apa_quantities_terms <- function(design) {
  unique(c(if (!is.null(design$cells)) design$descriptives,
           "b", "se", design$statistic, "p",
           if (isTRUE(design$ci)) c("ci_lower", "ci_upper"),
           design$extra,
           if (isTRUE(design$model)) c(design$effect_size, "f", "df1", "df2", "p_model")))
}

unregister_handler <- function(name) {
  if (exists(name, envir = .registry, inherits = FALSE)) rm(list = name, envir = .registry)
  invisible(name)
}

get_handler <- function(name) {
  if (!exists(name, envir = .registry, inherits = FALSE)) {
    stop("No handler registered under '", name, "'.", call. = FALSE)
  }
  get(name, envir = .registry, inherits = FALSE)
}

#' List registered handlers
#'
#' @return Character vector of handler names, sorted.
#' @export
#' @examples
#' handlers()
handlers <- function() sort(ls(.registry))

# Derived sets (ADR 0013) -------------------------------------------------------
# Each takes a handler, as get_handler() returns it. Only the reasons and the
# extra choices are declared; everything else is computed from `apa`,
# `sufficient` and `relations`.

# What the sufficient set needs that an APA-style paper does not report.
# A regression reports b, SE and the model's R squared, which the relations take as
# inputs: what an APA set reaches through them counts as reported, so the
# sufficient quantities that follow from it (r from b and the SDs) are not missing.
# Redefined by ADR 0032: the additions no exact identity covers (a covered one, such as r
# in a simple regression, is reached from the APA numbers and is not missing).
missing_quantities <- function(h) {
  rows <- complementary_table(h)
  rows$quantity[rows$kind == "addition" & is.na(rows$covered)]
}

# The additions covered by an exact identity, as quantity name to the identity's words.
covered_additions <- function(h) {
  rows <- complementary_table(h)
  rows <- rows[rows$kind == "addition" & !is.na(rows$covered), , drop = FALSE]
  stats::setNames(rows$covered, rows$quantity)
}

# Everything a test's output has beyond the APA set (ADR 0039): the additions its sufficient
# set needs (ADR 0032) and its conventional extras (ADR 0034). One row each: `kind`, the
# addition's `why` and `covered` identity (NA for an extra, and for an addition no identity
# covers), `values` (how many numbers it takes, see quantity_values()) and `reached` (a
# relation uses it, so check_reported() can check it). coverage_table() and
# complementary_stats() both read this, so they cannot disagree.
complementary_table <- function(h) {
  quantities <- c(names(h$additions), names(h$extras))
  per_kind <- c(length(h$additions), length(h$extras))
  text_of <- function(field) {
    vapply(h$additions, function(a) if (is.null(a[[field]])) NA_character_ else a[[field]],
           character(1), USE.NAMES = FALSE)
  }
  data.frame(
    quantity = as.character(quantities),
    kind = rep(c("addition", "extra"), per_kind),
    why = c(text_of("why"), rep(NA_character_, per_kind[2L])),
    covered = c(text_of("covered"), rep(NA_character_, per_kind[2L])),
    values = vapply(quantities, quantity_values, character(1), h = h, USE.NAMES = FALSE),
    # a whole matrix (r_all, xz) is covered through its elements; it is no single box
    reached = quantities %in% setdiff(relation_quantities(h), matrix_quantities(names_used(h))),
    stringsAsFactors = FALSE
  )
}

# The handler's relations at every test argument that changes them (the factorial ANOVA's
# three effects).
all_relations <- function(h) {
  if (!is.null(h$relations_at) && "effect" %in% h$test_args) {
    return(unlist(lapply(c("A", "B", "AB"), function(effect) {
      relations_at(h, list(effect = effect))
    }), recursive = FALSE))
  }
  h$relations
}

# The quantities some relation uses, coefficient dropped. A goodness-of-fit test's H0
# proportions enter its relations as a test argument, so they count. The matrix quantities
# `r_all` and `xz` count when every one of their elements is used (matrix_quantities()).
relation_quantities <- function(h) {
  named <- names_used(h)
  c(relation_bases(named), intersect("p0", h$test_args), matrix_quantities(named))
}

# Every quantity name (coefficient kept) some relation of the handler takes or gives.
names_used <- function(h) {
  as.character(unlist(lapply(all_relations(h), function(rel) c(rel$inputs, rel$output))))
}

# The whole-matrix quantities a regression's relations take element by element: `r_all`, the
# correlation of every pair of the model's variables ("r:a|b"), and `xz`, the moments of the
# product term (its mean, its SD and its correlations with every other variable). One counts
# only when every element is a quantity some relation uses, so a relation that took part of
# the matrix would not make the whole of it checkable.
matrix_quantities <- function(named) {
  vars <- sub("^m:", "", grep("^m:", named, value = TRUE))
  pairs <- strsplit(sub("^r:", "", grep("^r:.+[|]", named, value = TRUE)), "|", fixed = TRUE)
  linked <- function(a, b) any(vapply(pairs, setequal, logical(1), c(a, b)))
  with_all <- function(v) all(vapply(setdiff(vars, v), linked, logical(1), v))
  found <- character()
  if (length(vars) >= 2L && all(vapply(vars, with_all, logical(1)))) found <- "r_all"
  product <- grep(":", vars, fixed = TRUE, value = TRUE)
  moments <- function(v) all(c(paste0("m:", v), paste0("sd:", v)) %in% named) && with_all(v)
  if (length(product) > 0L && all(vapply(product, moments, logical(1)))) found <- c(found, "xz")
  found
}

# How many numbers a quantity takes in a test: one per condition (or category), one per
# coefficient ("beta:wt"), one per regression of a mediation ("r2:a"), or one.
quantity_values <- function(h, quantity) {
  if (quantity %in% c(h$per_cell, "p0")) return("per_condition")
  named <- as.character(unlist(lapply(all_relations(h), function(rel) c(rel$inputs, rel$output))))
  if (!any(startsWith(named, paste0(quantity, ":")))) return("one")
  if (quantity %in% c("r2", "f", "df1", "df2", "p_model", "adj_r2")) "per_model" else "per_term"
}

# An appendix extra (ADR 0031): `label` is the row's name, `value` a
# `function(s, answers, digits)` returning the number (one per row, named by the row labels
# when it has several) or NULL when the stored summaries do not determine it, `bounded` whether
# the number cannot exceed 1 in absolute value (APA style drops its leading zero).
appendix_extra <- function(label, value, bounded) {
  stopifnot(is.character(label), length(label) == 1L, is.function(value),
            is.logical(bounded), length(bounded) == 1L)
  structure(list(label = label, value = value, bounded = bounded), class = "appendix_extra")
}

is_appendix_extra <- function(x) inherits(x, "appendix_extra")

# What a test accepts in check_reported() (ADR 0031): the APA set, the sufficient set, every
# quantity its relations name and its appendix extras. Anything else is a known quantity of
# another test.
applicable_quantities <- function(h) {
  relations <- all_relations(h)
  unique(c(h$apa, sufficient_bases(h),
           relation_bases(unlist(lapply(relations, function(rel) c(rel$inputs, rel$output)))),
           names(h$extras)))
}

# The sufficient quantities as the relations name them: `r_all`, the correlations of every
# pair of variables, is the quantity `r` (per pair, "r:wt|hp") in the moment relations.
sufficient_bases <- function(h) {
  if ("r_all" %in% h$sufficient) union(h$sufficient, "r") else h$sufficient
}

# The relations' input and output names without the coefficient ("b:wt" -> "b").
relation_bases <- function(names) unique(quantity_base(names))

closure_under_relations <- function(h, known) {
  repeat {
    outputs <- unlist(lapply(h$relations, function(rel) {
      if (all(relation_bases(rel$inputs) %in% known)) quantity_base(rel$output)
    }))
    grown <- union(known, outputs)
    if (length(grown) == length(known)) return(known)
    known <- grown
  }
}

# Everything the relations reach from `sufficient`, itself included: add the
# output of every relation whose inputs are all known until nothing changes.
# Meta that is not a quantity (the test value mu) is not an input, and the
# relations are the ones at their defaults (mu = 0); per-cell quantities count
# as one name, as in `relation()`. A regression's coefficients (b, SE) and model R
# squared are inputs nothing computes: they are what a paper reports and the
# relations cohere, so a terms design starts from them too, and the relations
# reach the rest (t, p, the CI, F).
reached_quantities <- function(h) {
  reached <- sufficient_bases(h)
  if (!is.null(h$design$terms)) {
    inputs <- unlist(lapply(h$relations, function(rel) relation_bases(rel$inputs)))
    outputs <- unlist(lapply(h$relations, function(rel) quantity_base(rel$output)))
    reached <- union(reached, setdiff(inputs, outputs))
  }
  repeat {
    outputs <- unlist(lapply(h$relations, function(rel) {
      if (all(relation_bases(rel$inputs) %in% reached)) quantity_base(rel$output)
    }))
    grown <- union(reached, outputs)
    if (length(grown) == length(reached)) return(reached)
    reached <- grown
  }
}

# The APA quantities that are derived from the sufficient set, in APA order. The
# ones in `sufficient` itself are the data, not a check, so they are left out.
checkable_quantities <- function(h) {
  setdiff(intersect(h$apa, reached_quantities(h)), h$sufficient)
}

# The APA quantities that are neither in `sufficient` nor reached.
unreached_quantities <- function(h) {
  setdiff(h$apa, c(h$sufficient, reached_quantities(h)))
}

# The choices to declare: each kind of variant the relations vary over, with
# its variants, then the handler's declared extras.
handler_choices <- function(h) {
  labels <- c(tail = "tails", level = "confidence level", test = "test",
              convention = "effect-size convention")
  kinds <- relation_variant_kinds()
  from_relations <- unlist(lapply(kinds, function(kind) {
    of_kind <- Filter(function(rel) kind %in% names(rel$variants), h$relations)
    if (length(of_kind) == 0L) return(NULL)
    codes <- unique(unlist(lapply(of_kind, function(rel) rel$variants[[kind]])))
    label <- if (kind == "test" && all(codes %in% ss_type_codes())) {
      "SS type for unbalanced designs"
    } else {
      labels[[kind]]
    }
    paste0(label, " (", paste(variant_label(codes), collapse = ", "), ")")
  }))
  c(from_relations, h$choices)
}

# The test arguments a handler's relations can take (`test_args`).
test_arg_names <- function() c("mu", "dims", "p0", "effect", "balanced", "k", "terms", "variables")

# Display ---------------------------------------------------------------------

# Quantities as a reader writes them: "M, SD per condition" for the ones with
# one value per condition (when there is more than one), "CI" for both bounds.
display_quantities <- function(h, quantities) {
  if (length(quantities) == 0L) return(character())
  unit <- if (identical(h$design$effect_size, "r") || !is.null(h$design$terms)) {
    "variable"
  } else {
    "condition"
  }
  labels <- c(m = "M", sd = "SD", f = "F", chisq = "chisq", eta2 = "eta2", n_total = "N",
              v = "V", p0 = "H0 proportions", b = "b", se = "SE", r2 = "R\u00b2",
              p_model = "model p", adj_r2 = "adjusted R\u00b2", omega2 = "omega2",
              partial_eta2 = "partial eta2", partial_omega2 = "partial omega2",
              beta = "standardized beta", indirect = "a\u00b7b", r_all = "the correlations",
              xz = "the X\u00b7Z moments")
  labels[names(h$labels)] <- h$labels
  label <- function(q) if (q %in% names(labels)) labels[[q]] else q
  grouped <- if (is.null(h$cells) || (!is.na(h$cells) && h$cells < 2L)) character() else
    setdiff(intersect(quantities, h$per_cell), names(h$labels))
  items <- character()
  for (q in quantities) {
    if (q %in% grouped) {
      if (q == grouped[1L]) {
        items <- c(items, paste0(paste(vapply(grouped, label, character(1)), collapse = ", "),
                                 " per ", unit))
      }
    } else if (q == "ci_upper" && "ci_lower" %in% quantities) {
      next
    } else if (q %in% c("indirect_ci_lower", "indirect_ci_upper")) {
      # The indirect effect and its CI read as one item (ADR 0020 point 7).
      if ("indirect" %in% quantities) next
      items <- c(items, if (q == "indirect_ci_lower") "the CI of a\u00b7b" else next)
    } else if (q == "indirect" &&
                 any(c("indirect_ci_lower", "indirect_ci_upper") %in% quantities)) {
      items <- c(items, "a\u00b7b and its CI")
    } else {
      items <- c(items, if (q == "ci_lower" && "ci_upper" %in% quantities) "CI" else label(q))
    }
  }
  items
}
