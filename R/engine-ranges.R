# The range engine: one handler's relations against the reported numbers.

# Can a count-like quantity be non-integer here (Welch's df)? Only under the variants the
# handler lists for it, and not when `variants` fixes the choice to others (Student).
is_fractional <- function(entry, quantity, variants) {
  fractional_under <- entry$fractional[[quantity_base(quantity)]]
  if (is.null(fractional_under)) return(FALSE)
  # The other variants of the same kind (Student, next to Welch) keep the count exact:
  # fixing one of those, and none of the fractional ones, makes the count exact.
  kinds <- unlist(lapply(entry$relations, function(rel) rel$variants), recursive = FALSE)
  same_kind <- Find(function(kind) any(fractional_under %in% kind), kinds)
  exact_under <- setdiff(same_kind, fractional_under)
  !(any(exact_under %in% variants) && !any(fractional_under %in% variants))
}

check_handler <- function(handler, ..., variants = NULL, mu = 0, dims = NULL, p0 = NULL,
                          effect = NULL, k = NULL, variables = NULL) {
  entry <- get_handler(handler)
  if ("effect" %in% entry$test_args && is.null(effect)) {
    abort_input(
      "A factorial ANOVA is checked one effect at a time: name it with ",
      "`effect = \"A\"`, `\"B\"` or `\"AB\"`."
    )
  }
  args <- test_arguments(mu = mu, dims = dims, p0 = p0, effect = effect, k = k,
                         variables = variables)
  dots <- list(...)
  has_terms <- !is.null(entry$design$terms)
  if (has_terms) {
    # A regression names its coefficients ("b:wt"): the relations are built for them.
    coefficient_names <- names(dots)[quantity_base(names(dots)) %in% coefficient_quantities()]
    found <- unique(sub("^[^:]*:", "", coefficient_names[grepl(":", coefficient_names)]))
    if (length(found) > 0L) args$terms <- found
  }
  entry$relations <- applicable_relations(relations_at(entry, args), variants)
  if (length(entry$relations) == 0L) {
    abort_input(
      "reprokit has no relations to check ", analysis_name(entry),
      " against reported numbers. Tests it can check: ",
      paste(names(check_tests()), collapse = ", "), "."
    )
  }
  reported <- dots
  if (length(reported) > 0L && (is.null(names(reported)) || any(!nzchar(names(reported))))) {
    abort_input("Every reported number must be named by its quantity, for example t = \"2.85\".")
  }
  check_quantity_names(names(reported), "reported quantity", terms = has_terms)
  # A known quantity that this test does not have (r2 for chisq, d for pearson) is a usage
  # error that names the ones it does (ADR 0031).
  applicable <- applicable_quantities(entry)
  inapplicable <- unique(names(reported)[!quantity_base(names(reported)) %in% applicable])
  if (length(inapplicable) > 0L) {
    abort_input(
      paste0("`", inapplicable, "`", collapse = ", "), if (length(inapplicable) == 1L) {
        " does not apply to "
      } else {
        " do not apply to "
      }, analysis_name(entry), ". Quantities it takes: ",
      paste0("`", applicable, "`", collapse = ", "), "."
    )
  }
  check_arity(reported, entry$cells, entry$per_cell)
  intervals <- Map(function(x, quantity) {
    as_count <- quantity_base(quantity) %in% c("n", "df", "df1", "df2", "n_total") &&
      !is_fractional(entry, quantity, variants)
    restrict_to_domain(interval_bounds(reported_value(x, as_count = as_count)), quantity, x,
                       entry$domains)
  }, reported, names(reported))
  notes <- character()
  if (has_terms && "k" %in% entry$test_args) {
    # k is the model's df1: read it when F's df1 is reported exactly, else it stays
    # unknown (never the number of terms reported).
    if (is.null(k) && !is.null(intervals$df1)) {
      bounds <- interval_bounds(intervals$df1)
      if (length(bounds$lower) == 1L && bounds$lower == bounds$upper && bounds$lower >= 1) {
        args$k <- bounds$lower
        entry$relations <- applicable_relations(relations_at(entry, args), variants)
      }
    }
    if (is.null(args$k) && any(c("n", "df2") %in% names(reported))) {
      notes <- paste("n and df2 are not checked against each other: that needs k, the number",
                     "of predictor columns. Give `k` or report df1.")
    }
  }
  # A balanced design has one SS type: the handler drops the variant when every cell
  # size is reported exactly and equal. Anything less certain keeps the variants.
  if ("balanced" %in% entry$test_args && is_balanced_report(intervals$n)) {
    balanced <- relations_at(entry, c(args, list(balanced = TRUE)))
    entry$relations <- applicable_relations(balanced, variants)
  }
  implied_inputs <- derive_implied_inputs(entry$relations, intervals)
  evaluations <- evaluate_relations(entry$relations, intervals, variants, implied_inputs)

  number_status <- number_statuses(reported, evaluations, entry$relations, implied_inputs,
                                   intervals, entry)
  # An H0 proportions vector the user gave is as good as a reported one for the
  # level; the uniform default is not (ADR 0016 point 7).
  known <- c(names(reported), names(implied_inputs), if (!is.null(p0)) "p0")
  level <- coverage_level(entry, known, unique(evaluations$relation))
  implied <- implied_ranges(entry, intervals, evaluations)
  structure(list(
    handler = handler,
    numbers = number_status,
    level = level,
    ceiling = check_ceiling(entry$relations, entry),
    ceiling_level = check_ceiling_level(entry$relations, entry),
    missing = missing_numbers(entry, known, level, implied),
    variants = variant_fits(evaluations),
    relations = evaluations,
    implied = implied,
    implied_inputs = implied_inputs,
    checked = any(evaluations$checked & evaluations$falsifies),
    notes = c(notes, convention_notes(number_status)),
    consistent = !any(number_status$status == "inconsistent")
  ), class = "reprokit_check")
}

# Drop the relations that need a fixed variant (`requires_fixed`) when `variants` does not
# fix it: it names no value of one of the relation's kinds, or names one the relation lacks.
applicable_relations <- function(relations, variants) {
  Filter(function(rel) {
    if (length(rel$requires_fixed) == 0L) return(TRUE)
    all(vapply(rel$requires_fixed, function(kind) {
      values <- rel$variants[[kind]]
      of_kind <- unique(unlist(lapply(relations, function(other) other$variants[[kind]])))
      named <- intersect(variants, of_kind)
      length(named) > 0L && all(named %in% values)
    }, logical(1)))
  }, relations)
}

# TRUE when n is reported for every cell, each exactly (a count) and all equal.
is_balanced_report <- function(n) {
  if (is.null(n)) return(FALSE)
  bounds <- interval_bounds(n)
  length(bounds$lower) > 1L && all(bounds$lower == bounds$upper) &&
    length(unique(bounds$lower)) == 1L
}

# The handler's relations at the test arguments `args` (a named list of plain
# numbers: `mu` for the t handlers, `dims` and `p0` for the chi-squared handlers; the
# factorial ANOVA also takes `effect`, a string, and the internal flag `balanced`).
# A handler registered with `relations = function(<its test arguments>)` builds
# them here; one with a fixed list has no test arguments. An argument the handler
# does not declare is an error rather than silently ignored.
relations_at <- function(entry, args = list()) {
  for (name in names(args)) {
    value <- args[[name]]
    if (name == "effect") {
      if (!(is.character(value) && length(value) == 1L && value %in% c("A", "B", "AB"))) {
        abort_input("`effect` must be one of \"A\", \"B\" or \"AB\".")
      }
    } else if (name == "terms") {
      if (!(is.character(value) && length(value) >= 1L && !anyNA(value) && all(nzchar(value)))) {
        abort_input("`terms` must be coefficient names.")
      }
    } else if (name == "variables") {
      check_moment_variables(value)
    } else if (name == "k") {
      if (!(is.numeric(value) && length(value) == 1L && is.finite(value) && value >= 1 &&
              value == round(value))) {
        abort_input("`k` must be one whole number, at least 1 (the number of predictor columns).")
      }
    } else if (name == "balanced") {
      if (!(is.logical(value) && length(value) == 1L && !is.na(value))) {
        abort_input("`balanced` must be TRUE or FALSE.")
      }
    } else if (!is.numeric(value) || length(value) < 1L || any(!is.finite(value))) {
      abort_input(
        "`", name, "` must be ", if (name == "mu") "one finite number" else
          "finite numbers", "."
      )
    }
    if (name == "mu" && length(value) != 1L) abort_input("`mu` must be one finite number.")
    if (!name %in% entry$test_args) {
      abort_input(
        "`", name, "` does not apply to ", analysis_name(entry),
        if (length(setdiff(entry$test_args, "terms")) > 0L) {
          paste0("; it takes ", paste0("`", setdiff(entry$test_args, "terms"), "`",
                                       collapse = ", "))
        } else {
          " (it takes none)"
        }, "."
      )
    }
  }
  if (is.null(entry$relations_at)) return(entry$relations)
  do.call(entry$relations_at, args)
}

# The test's plain name for messages, from the handler's `analysis` label without its
# parenthetical: "Independent-samples t-test (Student, Welch)" -> "independent-samples t-test".
# A name (Pearson, Student, Welch) or an acronym keeps its capital.
analysis_name <- function(handler) {
  x <- sub(" \\(.*$", "", handler$analysis)
  if (grepl("^[A-Z][a-z]", x) && !grepl("^(Pearson|Student|Welch)", x)) {
    x <- paste0(tolower(substr(x, 1L, 1L)), substring(x, 2L))
  }
  x
}

handlers_with_relations <- function() {
  Filter(function(name) length(get_handler(name)$relations) > 0L, handlers())
}

# Inputs the paper did not report but a reported output determines exactly: for a
# relation with an `inverse` and one input (df from n), the integer inputs whose
# output lies in the reported output's interval. Returns a named list of
# list(lower, upper, from = output quantity); empty when the snapped interval is empty.
derive_implied_inputs <- function(relations, intervals) {
  implied <- list()
  for (rel in relations) {
    input <- rel$inputs[1L]
    if (is.null(rel$inverse) || input %in% names(intervals) || input %in% names(implied) ||
          !rel$output %in% names(intervals)) {
      next
    }
    target <- interval_bounds(intervals[[rel$output]])
    if (length(target$lower) != 1L) next
    lower <- rel$inverse(target$lower)
    upper <- rel$inverse(target$upper)
    if (!is.finite(lower) || !is.finite(upper)) next
    # Floating-point slack only, as in intervals_overlap(): the input is an integer.
    slack <- 1e-9 * max(1, abs(c(lower, upper)))
    lower <- ceiling(lower - slack)
    upper <- floor(upper + slack)
    if (lower <= upper) {
      implied[[input]] <- list(lower = lower, upper = upper, from = rel$output)
    }
  }
  implied
}

# A relation that computes the very quantity an implied input was derived from
# would check that quantity against itself; it never runs.
uses_own_output <- function(rel, implied) {
  any(vapply(rel$inputs, function(input) {
    identical(implied[[input]]$from, rel$output)
  }, logical(1)))
}

# Two checks per reported number (ADR 0036), as two passes of the same evaluation loop:
#   descriptives  the relations recomputed from the reported descriptives alone (n, m, sd, r
#                 and sample sizes). A reported number that is not a descriptive is
#                 unavailable here, so what it would be flows on as the value derived for it.
#   results       the relations with at least one input that is a reported result (or a
#                 count implied by one): p from the reported t and df, d from t and n.
# The layer of a row is derived from its inputs, never declared by a handler.
# One row per relation and variant whose inputs are available. `checked` says the output
# is reported too, so `fits` is a comparison; otherwise only the derived range is recorded.
evaluate_relations <- function(relations, intervals, variants, implied = list()) {
  known_variants <- unique(unlist(lapply(relations, `[[`, "variants")))
  unknown <- setdiff(variants, known_variants)
  if (length(unknown) > 0L) {
    abort_input(
      "Unknown variant: ", paste0("'", unknown, "'", collapse = ", "),
      ". This test has: ", paste(known_variants, collapse = ", "), "."
    )
  }
  # Shared by the passes of one call (never across calls): see sd_stationary().
  memo <- new.env(parent = emptyenv())
  joint <- joint_variant_kinds(relations, variants)
  assignments <- if (length(joint) == 0L) {
    list(NULL)
  } else {
    grid <- expand.grid(joint, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
    lapply(seq_len(nrow(grid)), function(i) vapply(grid, function(column) column[i], character(1)))
  }
  # The descriptives pass runs once per joint choice of the kinds that intermediate numbers
  # depend on (the test: t and df differ between Student and Welch), so that the derived
  # number a later relation uses is the one that choice gives. A relation that did not run
  # in every pass (a value it lacks, a range that is not finite) is dropped from all of
  # them: ambiguity resolves towards silence.
  passes <- lapply(assignments, function(assignment) {
    evaluation_pass(relations, intervals, variants, implied, "descriptives", assignment, memo)
  })
  ran_every <- Reduce(intersect, lapply(passes, `[[`, "ran"))
  from_descriptives <- do.call(rbind, lapply(seq_along(passes), function(i) {
    rows <- passes[[i]]$rows
    rows <- rows[rows$relation %in% ran_every, , drop = FALSE]
    if (i > 1L) {
      # A row that depends on no joint kind is the same in every pass: keep it once.
      depends <- Reduce(`|`, lapply(names(joint), function(kind) !is.na(rows[[kind]])),
                        rep(FALSE, nrow(rows)))
      rows <- rows[depends, , drop = FALSE]
    }
    rows
  }))
  from_results <- evaluation_pass(relations, intervals, variants, implied, "results", NULL, memo)
  rows <- rbind(from_descriptives, from_results$rows)
  rownames(rows) <- NULL
  attr(rows, "ran") <- list(descriptives = ran_every, results = from_results$ran)
  rows
}

empty_evaluations <- function() {
  kind_columns <- lapply(stats::setNames(nm = relation_variant_kinds()),
                         function(kind) character())
  head_columns <- list(relation = character(), variant = character(), kind = character())
  tail_columns <- list(output = character(), inputs = character(), layer = character(),
                       falsifies = logical(), checked = logical(), fits = logical(),
                       derived_lower = numeric(), derived_upper = numeric(),
                       chain = character(), stringsAsFactors = FALSE)
  do.call(data.frame, c(head_columns, kind_columns, tail_columns))
}

# A sample size or another descriptive: what the descriptives layer starts from.
is_descriptive <- function(quantity) {
  quantity_base(quantity) %in% c(descriptive_quantities(), "n_total")
}

# The kinds of variant a later relation depends on, with the values to try: the kinds of
# the relations whose output another relation takes as an input (the test, for t and df),
# restricted to the values `variants` names for the kind, if any. A kind with a single
# value needs no choice.
joint_variant_kinds <- function(relations, variants) {
  consumed <- unique(unlist(lapply(relations, `[[`, "inputs")))
  feeding <- Filter(function(rel) rel$output %in% consumed, relations)
  kinds <- intersect(relation_variant_kinds(),
                     unlist(lapply(feeding, function(rel) names(rel$variants))))
  values <- lapply(stats::setNames(nm = kinds), function(kind) {
    all_values <- unique(unlist(lapply(feeding, function(rel) rel$variants[[kind]])))
    named <- intersect(all_values, variants)
    if (length(named) > 0L) named else all_values
  })
  Filter(function(v) length(v) > 1L, values)
}

# One pass of the loop. `layer` "descriptives" starts from the reported descriptives only
# and keeps every row; "results" starts from everything reported (and the counts implied
# by it) and keeps the rows of relations with at least one input that is not a descriptive.
# `assignment` fixes one value of each joint kind (descriptives pass only). Returns the rows
# and the names of the relations that ran (finite) in this pass.
evaluation_pass <- function(relations, intervals, variants, implied, layer, assignment, memo) {
  rows <- list()
  from_results <- layer == "results"
  # Unreported outputs become available as inputs to later relations with the range derived
  # for them (so p can be checked from r and n through t). An implied input (n from df) is
  # available in the results layer but is not in `intervals`: nothing is checked against it.
  available <- if (from_results) {
    c(intervals, lapply(implied, function(x) x[c("lower", "upper")]))
  } else {
    intervals[is_descriptive(names(intervals))]
  }
  # Reported results and implied counts are tainted, and so is whatever is derived from them.
  tainted <- if (from_results) {
    c(names(intervals)[!is_descriptive(names(intervals))], names(implied))
  } else {
    character()
  }
  # What each derived number depends on: the joint kinds, and the relations that produced it.
  depends <- list()
  chains <- list()
  done <- character()
  ran <- character()
  derived_outputs <- character()
  repeat {
    progressed <- FALSE
    for (rel in relations) {
      if (rel$name %in% done || !all(rel$inputs %in% names(available)) ||
            (from_results && uses_own_output(rel, implied))) {
        next
      }
      allowed <- restrict_variants(rel$variants, variants)
      own <- intersect(names(assignment), names(allowed))
      if (any(!vapply(own, function(kind) assignment[[kind]] %in% allowed[[kind]],
                      logical(1)))) {
        next
      }
      for (kind in own) allowed[[kind]] <- assignment[[kind]]
      done <- c(done, rel$name)
      progressed <- TRUE
      first_row <- length(rows) + 1L
      from_inputs <- unlist(depends[rel$inputs])
      extra <- assignment[setdiff(intersect(names(assignment), from_inputs), own)]
      chain <- unique(unlist(chains[rel$inputs]))
      has_tainted_input <- any(rel$inputs %in% tainted)
      lower <- Inf
      upper <- -Inf
      finite <- TRUE
      for (variant in variant_combinations(allowed)) {
        derived <- relation_range(rel, available, variant, memo)
        # A range that is not finite (NaN or infinite) is "not evaluable", never
        # "does not fit": the whole relation is skipped as if an input were missing.
        # Not just that combination: with the others alone, a fit of the one that
        # could not be evaluated would be missed, and a derived output (df from n
        # and sd) would be narrower than the variants allow.
        if (!all(is.finite(derived))) {
          rows <- rows[seq_len(first_row - 1L)]
          finite <- FALSE
          break
        }
        lower <- min(lower, derived[["lower"]])
        upper <- max(upper, derived[["upper"]])
        checked <- rel$output %in% names(intervals)
        fits <- NA
        if (checked) {
          target <- interval_bounds(intervals[[rel$output]])
          fits <- intervals_overlap(derived[["lower"]], derived[["upper"]],
                                    target$lower, target$upper)
        }
        # Only relations with a reported result as an input are checked against the others.
        if (from_results && !has_tainted_input) next
        rows[[length(rows) + 1L]] <- evaluation_row(rel, variant, checked, fits, derived, layer,
                                                    chain, extra)
      }
      if (!finite) next
      ran <- c(ran, rel$name)
      if (!rel$output %in% names(available) || rel$output %in% derived_outputs) {
        # Hull over all combinations, so no variant is ruled out here. Relations
        # that share an output (the conventions of d, from different inputs) widen
        # it across all of them: the output fits if any of them fits.
        if (rel$output %in% derived_outputs) {
          lower <- min(lower, available[[rel$output]]$lower)
          upper <- max(upper, available[[rel$output]]$upper)
        }
        available[[rel$output]] <- list(lower = lower, upper = upper)
        derived_outputs <- union(derived_outputs, rel$output)
        depends[[rel$output]] <- union(depends[[rel$output]], c(from_inputs, own))
        chains[[rel$output]] <- union(chains[[rel$output]], c(chain, rel$name))
        if (has_tainted_input) tainted <- union(tainted, rel$output)
      }
    }
    if (!progressed) break
  }
  rows <- if (length(rows) == 0L) empty_evaluations() else do.call(rbind, rows)
  list(rows = rows, ran = ran)
}

# `variants` of a relation restricted to the values the user named: each value
# restricts only its own kind, and a kind with none of the named values keeps all.
restrict_variants <- function(variants, wanted) {
  if (length(variants) == 0L) return(NULL)
  lapply(variants, function(values) {
    keep <- intersect(values, wanted)
    if (length(keep) > 0L) keep else values
  })
}

# The value of each kind for one combination, as a named character vector (empty
# for a relation without variants). `combo` is what `fn` receives.
variant_values <- function(rel, combo) {
  if (is.null(combo)) return(character())
  if (is.null(names(combo))) stats::setNames(combo, names(rel$variants)) else combo
}

# One row per relation and combination of variants. `variant` and `kind` join the
# values and kinds with "+", in the same order; one column per kind holds the
# row's value or NA. A relation without variants of its own still carries the kinds its
# derived inputs depend on (`extra`: p from a t that the test decides carries the test), so
# that shared_choice() can link them. `chain` names the relations that derived its inputs.
evaluation_row <- function(rel, combo, checked, fits, derived, layer, chain = character(),
                           extra = NULL) {
  values <- c(variant_values(rel, combo), unlist(extra))
  values <- values[intersect(relation_variant_kinds(), names(values))]
  per_kind <- lapply(stats::setNames(nm = relation_variant_kinds()), function(kind) {
    if (kind %in% names(values)) values[[kind]] else NA_character_
  })
  variant_label <- if (length(values) > 0L) paste(values, collapse = "+") else NA_character_
  kind_label <- if (length(values) > 0L) paste(names(values), collapse = "+") else NA_character_
  head_columns <- list(relation = rel$name, variant = variant_label, kind = kind_label)
  tail_columns <- list(output = rel$output, inputs = paste(rel$inputs, collapse = ", "),
                       layer = layer, falsifies = rel$falsifies,
                       checked = checked, fits = fits,
                       derived_lower = derived[["lower"]], derived_upper = derived[["upper"]],
                       chain = paste(chain, collapse = ", "),
                       stringsAsFactors = FALSE)
  do.call(data.frame, c(head_columns, per_kind, tail_columns))
}

# A relation is told apart by its layer: p from t is one relation of the descriptives layer
# (from the t and df the descriptives give) and another of the results layer (from the
# reported t and df).
layer_key <- function(evaluations) {
  if (nrow(evaluations) == 0L) return(character())
  paste0(evaluations$layer, ":", evaluations$relation)
}

# A relation holds when at least one of its variants fits. That is the relation
# alone; shared_choice() adds the requirement that the relations agree on one
# choice per kind.
relation_outcomes <- function(evaluations) {
  checked <- evaluations[evaluations$checked, , drop = FALSE]
  keys <- layer_key(checked)
  names_checked <- unique(keys)
  data.frame(
    key = names_checked,
    holds = vapply(names_checked, function(key) any(checked$fits[keys == key]),
                   logical(1)),
    stringsAsFactors = FALSE
  )
}

# The two checks of each reported number, from the relations that involve it as an input
# or as the output, one layer at a time (layer_outcome()):
#   holds            - every relation involving it holds
#   fails            - one fails under every variant, or the relations of a component have
#                      no single choice of test, level and tail that satisfies them at once
#                      (we cannot tell which of its numbers is the wrong one). Relations
#                      that cannot falsify (`falsifies = FALSE`) never count here.
#   not reproducible - the output of such a relation, and none of its variants
#                      (conventions) reproduces it; a remark, not an accusation
#   unconfirmed      - none of the above, but it belongs to a relation whose output
#                      is reported and which could not be evaluated because another
#                      input is missing; `*_against` says which
#   NA               - no relation reaches it in that layer
# The descriptives layer only involves a number that is not a descriptive as the output of a
# relation: a reported t is not an input there, the t the descriptives give is.
# Overall status:
#   inconsistent  - either check fails
#   verified      - the output of a holding relation of the descriptives layer, i.e.
#                   recomputed from n, m or sd, never through a correlation (r, or the
#                   elements of the correlation matrix): a number that rests on one is
#                   coherent at most
#   coherent with the descriptives - holds against the descriptives, but the recomputation goes
#                   through a correlation
#   coherent with the results - holds, but only against other reported results, or as an input
#   not reproducible, unconfirmed, not checkable - as in the layers, in that order
# A number also counts as involved in a checked relation when it feeds that relation
# through unchecked ones (the chain): with r, df and p reported, t is derived from
# r and df (t_from_r, not checked since t is not reported) and then compared
# with p (p_from_t). r reaches p through that chain, so it is coherent, not
# "not checkable". Such relations are named in `*_against`. When a failing relation has a
# chain relation that is itself checked and holds, the numbers behind that chain relation
# are not blamed: the reported number it computes already agrees with them.
number_statuses <- function(reported, evaluations, relations, implied = list(),
                            intervals = NULL, entry = NULL) {
  layers <- c("descriptives", "results")
  ran <- attr(evaluations, "ran")
  if (is.null(ran)) {
    ran <- lapply(stats::setNames(nm = layers), function(layer) {
      unique(evaluations$relation[evaluations$layer == layer])
    })
  }
  evaluations$key <- layer_key(evaluations)
  outcomes <- relation_outcomes(evaluations)
  # Relations of a component with no fitting joint choice: each holds alone, but
  # no single analysis produces them all, so none counts as holding.
  jointly_failing <- unlist(lapply(shared_choice(evaluations), function(component) {
    if (any(component$fits)) NULL else component$relations
  }))
  by_name <- stats::setNames(relations, vapply(relations, `[[`, character(1), "name"))
  inputs_of <- function(names) {
    unique(unlist(lapply(by_name[intersect(names, names(by_name))], `[[`, "inputs")))
  }
  holds_key <- function(key) {
    i <- match(key, outcomes$key)
    !is.na(i) && outcomes$holds[i] && !key %in% jointly_failing
  }
  detail <- unique(evaluations[evaluations$checked,
                               c("key", "relation", "layer", "output", "inputs", "falsifies",
                                 "chain")])
  holding <- vapply(detail$key, holds_key, logical(1))
  chain_names <- strsplit(detail$chain, ", ", fixed = TRUE)
  direct <- strsplit(detail$inputs, ", ", fixed = TRUE)
  inputs_all <- lapply(seq_len(nrow(detail)), function(i) {
    union(direct[[i]], inputs_of(chain_names[[i]]))
  })
  # Whether a recomputation goes through a correlation, read from the declared inputs of the
  # relation and of the relations that derived its inputs (never from the values).
  through_correlation <- vapply(inputs_all, function(inputs) {
    any(is_correlation_quantity(inputs))
  }, logical(1))
  detail$correlation <- through_correlation
  inputs_blame <- lapply(seq_len(nrow(detail)), function(i) {
    open <- chain_names[[i]][!vapply(chain_names[[i]], function(name) {
      holds_key(paste0(detail$layer[i], ":", name))
    }, logical(1))]
    union(direct[[i]], inputs_of(open))
  })
  reported_names <- names(reported)
  outputs_of <- function(names) vapply(by_name[names], `[[`, character(1), "output")
  # What an unevaluated relation lacks: inputs neither reported nor derived.
  have_results <- c(reported_names, names(implied), outputs_of(ran$results))
  have_descriptives <- c(reported_names[is_descriptive(reported_names)],
                         outputs_of(ran$descriptives))
  stalled_results <- Filter(function(rel) {
    !rel$name %in% ran$results && rel$output %in% reported_names &&
      !uses_own_output(rel, implied) && any(!is_descriptive(rel$inputs))
  }, relations)
  lacking_results <- lapply(stalled_results, function(rel) setdiff(rel$inputs, have_results))
  # In the descriptives layer a relation lacks the descriptives its inputs are derived from.
  needs <- function(quantity, seen = character()) {
    if (quantity %in% have_descriptives) return(character())
    if (is_descriptive(quantity)) return(quantity)
    if (quantity %in% seen) return(NA_character_)
    options <- lapply(Filter(function(rel) rel$output == quantity, relations), function(rel) {
      parts <- unlist(lapply(rel$inputs, needs, seen = c(seen, quantity)))
      if (anyNA(parts)) NA_character_ else as.character(unique(parts))
    })
    options <- Filter(function(set) !anyNA(set), options)
    if (length(options) == 0L) NA_character_ else options[[which.min(lengths(options))]]
  }
  stalled_descriptives <- list()
  lacking_descriptives <- list()
  for (rel in relations) {
    if (rel$name %in% ran$descriptives || !rel$output %in% reported_names ||
          uses_own_output(rel, implied)) {
      next
    }
    lacking <- as.character(unique(unlist(lapply(rel$inputs, needs))))
    if (anyNA(lacking)) next
    stalled_descriptives[[length(stalled_descriptives) + 1L]] <- rel
    lacking_descriptives[[length(lacking_descriptives) + 1L]] <- lacking
  }
  show_chain <- function(rows) {
    unique(ifelse(nzchar(rows$chain), paste0(rows$relation, " (via ", rows$chain, ")"),
                  rows$relation))
  }
  waiting_text <- function(stalled, lacking, quantity, layer) {
    mine <- vapply(stalled, function(rel) {
      rel$output == quantity ||
        (quantity %in% rel$inputs && (layer == "results" || is_descriptive(quantity)))
    }, logical(1))
    waiting <- stalled[mine]
    lacking <- lacking[mine]
    keep <- drop_dominated_waiting(waiting, lacking)
    if (!any(keep)) return(NA_character_)
    paste(vapply(which(keep), function(i) {
      paste0(waiting[[i]]$name, if (length(lacking[[i]]) > 0L) {
        paste0(" (needs ", paste(lacking[[i]], collapse = ", "), ")")
      } else {
        " (not evaluable for these values)"
      })
    }, character(1)), collapse = "; ")
  }
  layer_outcome <- function(quantity, layer) {
    in_layer <- detail$layer == layer
    member <- vapply(seq_len(nrow(detail)), function(i) {
      quantity %in% if (holding[i]) inputs_all[[i]] else inputs_blame[[i]]
    }, logical(1))
    reaches <- in_layer & (detail$output == quantity |
                             (member & (layer == "results" | is_descriptive(quantity))))
    involved <- detail[reaches, , drop = FALSE]
    holds <- holding[reaches]
    # A failing relation that cannot falsify is set aside: it neither accuses
    # nor confirms. `unreproduced` is what it says about its own output.
    unreproduced <- involved[!holds & !involved$falsifies & involved$output == quantity, ,
                             drop = FALSE]
    keep <- holds | involved$falsifies
    involved <- involved[keep, , drop = FALSE]
    holds <- holds[keep]
    out <- list(outcome = NA_character_, against = NA_character_, range = NA_character_,
                involved = involved)
    if (nrow(involved) > 0L) {
      out$outcome <- if (any(!holds)) "fails" else "holds"
      out$against <- paste(show_chain(involved[if (any(!holds)) !holds else holds, ,
                                               drop = FALSE]), collapse = "; ")
      out$range <- derived_range_text(evaluations, detail, holding, quantity, layer, out$outcome,
                                      intervals)
    } else if (nrow(unreproduced) > 0L) {
      out$outcome <- "not reproducible"
      out$against <- paste0("no ", variant_kind_noun(unreproduced$relation, relations),
                            " tried reproduces it (", paste(unreproduced$relation, collapse = "; "),
                            ")")
    } else {
      text <- if (layer == "results") {
        waiting_text(stalled_results, lacking_results, quantity, layer)
      } else {
        waiting_text(stalled_descriptives, lacking_descriptives, quantity, layer)
      }
      if (!is.na(text)) {
        out$outcome <- "unconfirmed"
        out$against <- text
      }
    }
    out
  }
  # Today's hint for a number that holds only against other results: which relation from
  # descriptives would verify it, and what it needs.
  stalled_any <- Filter(function(rel) {
    !rel$name %in% c(ran$descriptives, ran$results) && rel$output %in% reported_names &&
      !uses_own_output(rel, implied)
  }, relations)
  have_any <- union(have_results, outputs_of(ran$descriptives))
  ceiling_level <- check_ceiling_level(relations, entry)
  per_quantity <- lapply(reported_names, function(quantity) {
    first <- layer_outcome(quantity, "descriptives")
    second <- layer_outcome(quantity, "results")
    outcomes <- c(first$outcome, second$outcome)
    status <- if ("fails" %in% outcomes) {
      "inconsistent"
    } else if (identical(first$outcome, "holds") && any(first$involved$output == quantity)) {
      # "Verified" never rests on a correlation: a recomputation that goes through one only
      # shows that the numbers agree with the descriptives including the correlation.
      made <- first$involved[first$involved$output == quantity, , drop = FALSE]
      if (any(!made$correlation)) status_verified() else status_with_descriptives()
    } else if ("holds" %in% outcomes) {
      # A number that only agrees as an input of a relation that holds (n, M, SD, r) is
      # "with the results", whether or not the relation goes through a correlation.
      status_with_results()
    } else if ("not reproducible" %in% outcomes) {
      "not reproducible"
    } else if ("unconfirmed" %in% outcomes) {
      "unconfirmed"
    } else {
      "not checkable"
    }
    # A correlation is not recomputed from anything, and a test whose result is itself a
    # correlation reaches nothing above "with the results".
    if ((identical(ceiling_level, status_with_results()) || is_correlation_quantity(quantity)) &&
          status %in% c(status_verified(), status_with_descriptives())) {
      status <- status_with_results()
    }
    parts <- c(first$against, second$against)
    against <- if (all(is.na(parts))) NA_character_ else paste(parts[!is.na(parts)],
                                                               collapse = "; ")
    if (status == status_with_descriptives()) {
      against <- paste0(against, "; verifying it needs the raw data")
    } else if (status == status_with_results()) {
      against <- paste0(against, upgrade_hint(quantity, stalled_any, have_any, relations,
                                              ceiling_level))
    }
    list(status = status, against = against, first = first, second = second)
  })
  field <- function(name, layer) {
    vapply(per_quantity, function(x) x[[layer]][[name]], character(1))
  }
  data.frame(
    quantity = reported_names,
    reported = vapply(reported, function(x) paste(x, collapse = ", "), character(1)),
    status = vapply(per_quantity, `[[`, character(1), "status"),
    checked_against = vapply(per_quantity, `[[`, character(1), "against"),
    descriptives = field("outcome", "first"),
    descriptives_against = field("against", "first"),
    descriptives_range = field("range", "first"),
    results = field("outcome", "second"),
    results_against = field("against", "second"),
    results_range = field("range", "second"),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

# What the output relations of a number derive for it, as "lower to upper": over the
# variants that fit when the check holds, over every variant of the failing relations when
# it fails. NA when no relation of the layer has the number as its output.
derived_range_text <- function(evaluations, detail, holding, quantity, layer, outcome,
                               intervals) {
  rows <- evaluations[evaluations$layer == layer & evaluations$output == quantity &
                        evaluations$checked, , drop = FALSE]
  if (outcome == "holds") {
    rows <- rows[rows$fits %in% TRUE, , drop = FALSE]
  } else {
    failing <- detail$key[!holding & detail$falsifies]
    rows <- rows[rows$key %in% failing, , drop = FALSE]
    # A one-sided p is the other tail's complement: a range spanning both tails says
    # nothing, so the two-sided one stands for the tail kind.
    if (any(rows$tail %in% "two.sided")) {
      rows <- rows[is.na(rows$tail) | rows$tail == "two.sided", , drop = FALSE]
    }
  }
  if (nrow(rows) == 0L) return(NA_character_)
  lower <- min(rows$derived_lower)
  upper <- max(rows$derived_upper)
  decimals <- reported_decimals(intervals[[quantity]])
  if (is.na(decimals)) {
    return(paste(format(signif(lower, 4L)), "to", format(signif(upper, 4L))))
  }
  # One decimal beyond the reported ones, rounded outwards so the range still contains the
  # derived values.
  scale <- 10^(decimals + 1L)
  paste(formatC(floor(lower * scale + 1e-9) / scale, format = "f", digits = decimals + 1L), "to",
        formatC(ceiling(upper * scale - 1e-9) / scale, format = "f", digits = decimals + 1L))
}

# The decimals a reported number carries, from the width of its rounding interval; NA for an
# exact count or an interval that is not one.
reported_decimals <- function(interval) {
  if (is.null(interval)) return(NA_integer_)
  bounds <- interval_bounds(interval)
  width <- bounds$upper[1L] - bounds$lower[1L]
  if (!is.finite(width) || width <= 0 || width > 1) return(NA_integer_)
  as.integer(round(-log10(width)))
}

# Of the relations waiting on the same number, those that lack strictly more than another
# one that also applies are redundant to list (ADR 0031): Student's df needs n alone,
# so "df from n and sd" is left out. `lacking` holds what each lacks; returns which to keep.
drop_dominated_waiting <- function(waiting, lacking) {
  vapply(seq_along(waiting), function(i) {
    !any(vapply(seq_along(waiting), function(j) {
      j != i && waiting[[j]]$output == waiting[[i]]$output && length(lacking[[j]]) > 0L &&
        all(lacking[[j]] %in% lacking[[i]]) && length(lacking[[j]]) < length(lacking[[i]])
    }, logical(1)))
  }, logical(1))
}

# What would raise a number that holds only against other results: the relations that compute
# it from descriptives (n, m, sd, r) and were not evaluated because an input is missing. A
# relation that needs no correlation would verify it. One that goes through a correlation only
# makes it coherent with the descriptives (above that it is the raw data), so it is offered as
# that. A test whose ceiling is "with the results" offers nothing. Empty when there is no
# candidate, or when nothing is missing (the relation was skipped for these values, so
# reporting more would not help). Appended to `checked_against`; the status does not change.
upgrade_hint <- function(quantity, stalled, have, relations, ceiling_level = "") {
  if (identical(ceiling_level, status_with_results())) return("")
  candidates <- Filter(function(rel) {
    rel$output == quantity && any(rel$inputs %in% descriptive_quantities()) &&
      length(setdiff(rel$inputs, have)) > 0L
  }, stalled)
  free <- vapply(candidates, function(rel) {
    all(vapply(rel$inputs, correlation_free, logical(1), relations = relations))
  }, logical(1))
  goal <- if (any(free)) "verify it" else "make it coherent with the descriptives"
  if (any(free)) candidates <- candidates[free]
  lacking <- lapply(candidates, function(rel) setdiff(rel$inputs, have))
  # A hint that needs strictly more than another hint of the same number is redundant
  # (Student's df from n alone makes "df from n and sd" noise); ADR 0031.
  keep <- vapply(seq_along(candidates), function(i) {
    !any(vapply(seq_along(candidates), function(j) {
      j != i && all(lacking[[j]] %in% lacking[[i]]) && length(lacking[[j]]) < length(lacking[[i]])
    }, logical(1)))
  }, logical(1))
  hints <- vapply(which(keep), function(i) {
    paste0(candidates[[i]]$name, " would ", goal, " (needs ",
           paste(lacking[[i]], collapse = ", "), ")")
  }, character(1))
  if (length(hints) == 0L) "" else paste0("; ", paste(hints, collapse = "; "))
}

# The levels a reported number can reach, best first.
status_verified <- function() "verified"
status_with_descriptives <- function() "coherent with the descriptives"
status_with_results <- function() "coherent with the results"

# The highest level a test can reach from summaries, read from its relations alone (never from
# the numbers a paper reported): "verified" when no relation takes a correlation; "with the
# descriptives" when a correlation enters together with per-variable summaries (m, sd), as in
# a paired t, a regression or a mediation; "with the results" when it enters with nothing
# else per variable, because the correlation is itself the result (a Pearson correlation).
check_ceiling_level <- function(relations, entry = NULL) {
  # A regression or mediation names its variables to get the moment relations (n, M, SD
  # and the correlations); without them the relation list lacks those, but the test's
  # ceiling does not change.
  if ("variables" %in% entry$test_args) return(status_with_descriptives())
  with_correlation <- Filter(function(rel) any(is_correlation_quantity(rel$inputs)), relations)
  if (length(with_correlation) == 0L) return(status_verified())
  with_summaries <- vapply(with_correlation, function(rel) {
    any(quantity_base(rel$inputs) %in% c("m", "sd"))
  }, logical(1))
  if (any(with_summaries)) status_with_descriptives() else status_with_results()
}

# The ceiling as the line the check prints.
check_ceiling <- function(relations, entry = NULL) {
  level <- check_ceiling_level(relations, entry)
  if (identical(level, status_verified())) {
    return("Highest level from summaries: verified")
  }
  paste0("Highest level from summaries: ", level, ". Verifying needs the raw data.")
}

# Whether a quantity can be had without a correlation: it is not one, and either nothing
# derives it (n, M, SD) or some relation derives it from inputs that are themselves free.
# Read from the declared inputs of the relations alone.
correlation_free <- function(quantity, relations, seen = character()) {
  if (is_correlation_quantity(quantity) || quantity %in% seen) return(FALSE)
  makers <- Filter(function(rel) rel$output == quantity, relations)
  if (length(makers) == 0L) return(TRUE)
  any(vapply(makers, function(rel) {
    all(vapply(rel$inputs, correlation_free, logical(1), relations = relations,
               seen = c(seen, quantity)))
  }, logical(1)))
}

# The kind of variant of the named relations, in words ("convention", "test").
variant_kind_noun <- function(relation_names, relations) {
  kinds <- unique(unlist(lapply(Filter(function(rel) rel$name %in% relation_names, relations),
                                function(rel) names(rel$variants))))
  if (length(kinds) == 1L) kinds else "variant"
}

statistic_quantities <- function() c("t", "f", "chisq")

# The per-coefficient quantities a regression check reads names for.
coefficient_quantities <- function() c("b", "se", "t", "df", "p", "ci_lower", "ci_upper", "beta")

# What a convention that did not fit means (ADR 0020 point 6): said once, in words.
convention_notes <- function(numbers) {
  bad <- numbers$status == "not reproducible"
  c(if (any(bad & quantity_base(numbers$quantity) == "beta")) {
    paste("beta is not evaluable as labelled: papers write beta for unstandardised b and the",
          "other way round, so a beta that does not equal b * SD_x / SD_y is not an error.")
  })
}

# Level from which quantities are reported (ADR 0010 decision 2), by the highest
# one reached:
#   3  the reported set contains the handler's `sufficient` set
#   2  some statistic (t, F, chi-square) can be recomputed from descriptives
#   1  some relation has all its numbers, output included, reported (and could
#      be evaluated)
#   0  none
# The level describes coverage, not agreement; consistency is reported apart.
# `evaluable` names the relations that could be evaluated, or NULL for all.
coverage_level <- function(handler, reported_names, evaluable = NULL) {
  if (!is.null(handler$sufficient) && all(handler$sufficient %in% reported_names)) {
    return(3L)
  }
  # A regression's sufficient set is named per variable once the variables are given
  # ("m:wt", "r:wt|hp"): it is complete when every input of the moment relations is reported.
  from_moments <- Filter(function(rel) grepl("_from_moments:", rel$name, fixed = TRUE),
                         handler$relations)
  if (length(from_moments) > 0L &&
        all(unlist(lapply(from_moments, function(rel) rel$inputs)) %in% reported_names)) {
    return(3L)
  }
  usable <- Filter(function(rel) {
    all(c(rel$inputs, rel$output) %in% reported_names) &&
      (is.null(evaluable) || rel$name %in% evaluable)
  }, handler$relations)
  if (any(vapply(usable, function(rel) {
    rel$output %in% statistic_quantities() && any(rel$inputs %in% descriptive_quantities())
  }, logical(1)))) {
    return(2L)
  }
  if (length(usable) > 0L) 1L else 0L
}

# For every relation with exactly one missing input and a reported output, the
# range of that input that would make the output fit (solve_for), intersected
# over the relations that constrain the same quantity.
implied_ranges <- function(handler, intervals, evaluations) {
  implied <- list()
  for (rel in handler$relations) {
    missing_inputs <- setdiff(rel$inputs, names(intervals))
    quantity <- missing_inputs[1L]
    if (length(missing_inputs) != 1L || !rel$output %in% names(intervals) ||
          is.null(solvable_bounds()[[quantity]])) {
      next
    }
    # A relation that cannot falsify (the d convention) says nothing about a
    # missing input: which convention was used is unknown, so ambiguity resolves
    # towards silence.
    if (!rel$falsifies) next
    # R squared = r^2 cannot say the sign of r: no range for r from it.
    if (rel$name == "r2_from_r") next
    # The variants are alternatives (one of them was used), so the missing input
    # may lie in the union of their ranges; relations are all true, so they intersect.
    # This does not apply the shared-choice rule of shared_choice() (one test and
    # one level across relations): it only ever widens the implied range, which
    # can keep a number consistent but never flag one, so ambiguity resolves
    # towards silence. Only the correlation CIs reach it, and they vary over level
    # alone.
    # A variant whose inversion is not proven (solve_for() gives NULL) leaves the
    # relation without a range for the missing input: it then says nothing (ADR 0042).
    found <- NULL
    for (variant in variant_combinations(rel$variants)) {
      one <- solve_for(rel, intervals, quantity, intervals[[rel$output]],
                       solvable_bounds()[[quantity]], variant)
      if (is.null(one)) {
        found <- NULL
        break
      }
      found <- if (is.null(found)) one else union_implied(found, one)
    }
    if (is.null(found)) next
    previous <- implied[[quantity]]
    implied[[quantity]] <- if (is.null(previous)) found else intersect_implied(previous, found)
  }
  implied
}

# The union of two feasible sets, as their hull (the grid scan gives intervals; a
# hull is wider, never narrower, so it can only keep a number consistent).
union_implied <- function(first, second) {
  if (!first$feasible) return(second)
  if (!second$feasible) return(first)
  list(lower = min(first$lower, second$lower), upper = max(first$upper, second$upper),
       feasible = TRUE,
       reaches_lower = (first$lower <= second$lower && first$reaches_lower) ||
         (second$lower <= first$lower && second$reaches_lower),
       reaches_upper = (first$upper >= second$upper && first$reaches_upper) ||
         (second$upper >= first$upper && second$reaches_upper),
       resolution = first$resolution)
}

intersect_implied <- function(first, second) {
  if (!first$feasible || !second$feasible) {
    return(list(lower = NA_real_, upper = NA_real_, feasible = FALSE,
                reaches_lower = FALSE, reaches_upper = FALSE, resolution = first$resolution))
  }
  lower <- max(first$lower, second$lower)
  upper <- min(first$upper, second$upper)
  list(lower = lower, upper = upper, feasible = lower <= upper,
       reaches_lower = first$reaches_lower && second$reaches_lower,
       reaches_upper = first$reaches_upper && second$reaches_upper,
       resolution = first$resolution)
}

format_implied <- function(found) {
  if (!found$feasible) return("no value is compatible")
  digits <- max(0L, ceiling(-log10(found$resolution)))
  limit <- if (found$reaches_lower || found$reaches_upper) " (up to the limit of its range)" else ""
  paste0(formatC(found$lower, format = "f", digits = digits), " to ",
         formatC(found$upper, format = "f", digits = digits), limit)
}

# Unreported quantities of the handler that would raise the level if reported.
# One row per quantity that raises the level on its own (`together` FALSE). When no
# single number does and the level is below the maximum (3), one extra row names the
# smallest set of unreported candidates that raises it only jointly: `quantity` is
# then the set ("m, sd, r"), `would_reach_level` the level the set reaches, and
# `together` TRUE. Among sets of the same size the one reaching the highest level wins,
# then the first in order (the handler's sufficient numbers before the rest).
missing_numbers <- function(handler, reported_names, level, implied) {
  candidates <- union(handler$apa, handler$sufficient)
  if (!is.null(handler$design$terms)) {
    # A coefficient's number is missing per coefficient: "se:wt", not "se".
    coefficient_names <- reported_names[quantity_base(reported_names) %in%
                                          coefficient_quantities() &
                                          grepl(":", reported_names, fixed = TRUE)]
    found <- unique(sub("^[^:]*:", "", coefficient_names))
    candidates <- unlist(lapply(candidates, function(q) {
      if (q %in% coefficient_quantities()) paste0(q, ":", found) else q
    }))
  }
  candidates <- setdiff(candidates, reported_names)
  plan <- coverage_plan(handler, reported_names, candidates)
  alone <- matrix(seq_along(candidates), nrow = 1L)
  reach <- stats::setNames(coverage_levels(plan, alone), candidates)
  singles <- candidates[reach > level]
  rows <- data.frame(
    quantity = singles,
    would_reach_level = unname(reach[singles]),
    implied_range = vapply(singles, function(quantity) {
      if (is.null(implied[[quantity]])) NA_character_ else format_implied(implied[[quantity]])
    }, character(1)),
    together = rep(FALSE, length(singles)),
    stringsAsFactors = FALSE, row.names = NULL
  )
  if (nrow(rows) == 0L && level < 3L) {
    ordered <- c(intersect(handler$sufficient, candidates),
                 setdiff(candidates, handler$sufficient))
    group <- smallest_joint_set(handler, reported_names, level, ordered)
    if (!is.null(group)) {
      rows <- data.frame(quantity = paste(group$set, collapse = ", "),
                         would_reach_level = group$level, implied_range = NA_character_,
                         together = TRUE, stringsAsFactors = FALSE)
    }
  }
  rows
}

# The smallest set of candidates that raises the level together (sizes 2 to 4), or NULL.
# The level of the reported names plus a set is the highest level among the "needs" it
# completes (coverage_plan), so the sets that raise it are exactly the needs above `level`
# and their supersets. Sizes are tried in order, so the smallest raising set is a need
# itself; among those the highest level wins, then the first that utils::combn() would
# list (the positions in `candidates` compared in order).
smallest_joint_set <- function(handler, reported_names, level, candidates) {
  plan <- coverage_plan(handler, reported_names, candidates)
  sizes <- lengths(plan$needs)
  # Needs of 0 or 1 names are left out: one of them raising the level means a single
  # candidate raises it (or the level is already higher), and missing_numbers() only
  # calls this when no single candidate does.
  raising <- plan$weights > level & sizes >= 2L
  for (size in seq_len(min(4L, length(candidates)))[-1L]) {
    here <- which(raising & sizes == size)
    if (length(here) == 0L) next
    top <- here[plan$weights[here] == max(plan$weights[here])]
    positions <- do.call(rbind, plan$needs[top])
    first <- top[do.call(order, as.data.frame(positions))[1L]]
    return(list(set = candidates[plan$needs[[first]]], level = plan$weights[first]))
  }
  NULL
}

# What coverage_level() needs, worked out once for a list of candidate quantities: the
# "needs", each the candidates (as sorted positions) that a relation, or the handler's
# sufficient set, still lacks beyond the reported names, with the level reached when they
# are all there (3 for the sufficient set, 2 for a relation whose output is a statistic
# and one of whose inputs is a descriptive, else 1). A need that contains a name which is
# no candidate can never be met and is dropped; needs that are equal are merged, keeping
# the highest level.
coverage_plan <- function(handler, reported_names, candidates) {
  keys <- character()
  needs <- list()
  weights <- integer()
  add <- function(required, weight) {
    absent <- unique(required[!required %in% reported_names])
    where <- match(absent, candidates)
    if (anyNA(where)) return(invisible())
    need <- sort(where)
    key <- paste(need, collapse = ",")
    at <- match(key, keys)
    if (is.na(at)) {
      keys <<- c(keys, key)
      needs <<- c(needs, list(need))
      weights <<- c(weights, weight)
    } else if (weight > weights[at]) {
      weights[at] <<- weight
    }
  }
  if (!is.null(handler$sufficient)) add(handler$sufficient, 3L)
  stat_out <- statistic_quantities()
  descriptive <- descriptive_quantities()
  for (rel in handler$relations) {
    add(c(rel$inputs, rel$output),
        if (rel$output %in% stat_out && any(rel$inputs %in% descriptive)) 2L else 1L)
  }
  list(n = length(candidates), needs = needs, weights = weights)
}

# The coverage level of the reported names plus each set of candidates (the columns of
# `chosen`, positions in the plan's candidates): coverage_level() for all at once.
coverage_levels <- function(plan, chosen) {
  sets <- ncol(chosen)
  size <- nrow(chosen)
  if (sets == 0L) return(integer())
  in_set <- matrix(FALSE, plan$n, sets)
  in_set[cbind(as.vector(chosen), rep(seq_len(sets), each = size))] <- TRUE
  levels <- integer(sets)
  for (i in seq_along(plan$needs)) {
    need <- plan$needs[[i]]
    if (length(need) > size) next
    ok <- rep(TRUE, sets)
    for (position in need) ok <- ok & in_set[position, ]
    levels <- pmax(levels, plan$weights[i] * ok)
  }
  levels
}

# The relations that can falsify, joined by the kinds of variant they share.
# Reported numbers come from one analysis, so they share one test and one level:
# letting each relation choose its variant separately accepts results that no
# single analysis produces (the lower CI bound at 90% and the upper at 99%; a t
# that only Student reproduces next to a CI that only Welch does).
# Two kinds share a component when some falsifying, checked relation varies over
# both (for the independent t: test and level, through the CI; the tail stands
# alone through p_from_t). Per component, an assignment (one value per kind) fits
# when every relation of the component fits under some row that agrees with the
# assignment on the kinds that relation varies over. Only relations that fit
# on their own take part: one that fails under every choice is already
# inconsistent, and letting it veto the joint choice would mark the numbers of
# the relations that hold (a correct lower bound, t) inconsistent with it.
# Relations that cannot falsify (the d conventions) never take part. Returns a
# list of components, each list(kinds, relations (the holding ones),
# assignments (a data frame), fits (logical)).
shared_choice <- function(evaluations) {
  rows <- evaluations[evaluations$checked & evaluations$falsifies, , drop = FALSE]
  if (nrow(rows) == 0L) return(list())
  rows$key <- layer_key(rows)
  kinds_of <- lapply(split(rows, rows$key), function(r) {
    Filter(function(kind) any(!is.na(r[[kind]])), relation_variant_kinds())
  })
  kinds_of <- Filter(function(kinds) length(kinds) > 0L, kinds_of)
  groups <- list()
  for (kinds in kinds_of) {
    linked <- vapply(groups, function(g) any(g %in% kinds), logical(1))
    groups <- c(groups[!linked], list(union(unlist(groups[linked]), kinds)))
  }
  lapply(groups, function(group) {
    group <- intersect(relation_variant_kinds(), group)
    relations <- names(kinds_of)[vapply(kinds_of, function(k) all(k %in% group), logical(1))]
    mine <- rows[rows$key %in% relations, , drop = FALSE]
    values <- lapply(stats::setNames(nm = group), function(kind) {
      v <- mine[[kind]]
      unique(v[!is.na(v)])
    })
    assignments <- expand.grid(values, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
    holding <- relations[vapply(relations, function(relation) {
      any(mine$fits[mine$key == relation])
    }, logical(1))]
    agrees <- function(i, relation) {
      fitting <- mine[mine$key == relation & mine$fits, , drop = FALSE]
      any(vapply(seq_len(nrow(fitting)), function(j) {
        all(vapply(kinds_of[[relation]], function(kind) {
          identical(fitting[[kind]][j], assignments[[kind]][i])
        }, logical(1)))
      }, logical(1)))
    }
    fits <- vapply(seq_len(nrow(assignments)), function(i) {
      length(holding) > 0L && all(vapply(holding, agrees, logical(1), i = i))
    }, logical(1))
    list(kinds = group, relations = holding, assignments = assignments, fits = fits)
  })
}

# Which variants fit, by kind (a confidence level, a tail, a test and a
# convention are different choices). For a kind that takes part in a falsifying
# relation a value fits when some fitting assignment of its component uses it
# (shared_choice()); when the component has no fitting assignment no value fits.
# A kind only the d conventions have is judged value by value: a convention fits
# when every relation evaluated under it fits.
variant_fits <- function(evaluations) {
  checked <- evaluations[evaluations$checked & !is.na(evaluations$variant), , drop = FALSE]
  # tail and level are always present (possibly empty); test and convention
  # only for handlers that have them.
  present <- Filter(function(kind) any(!is.na(checked[[kind]])), relation_variant_kinds())
  kinds <- intersect(relation_variant_kinds(), c("tail", "level", present))
  components <- shared_choice(evaluations)
  lapply(stats::setNames(nm = kinds), function(kind) {
    component <- Filter(function(c) kind %in% c$kinds, components)
    if (length(component) > 0L) {
      component <- component[[1L]]
      variants <- unique(component$assignments[[kind]])
      fits <- vapply(variants, function(v) {
        any(component$fits & component$assignments[[kind]] == v)
      }, logical(1))
    } else {
      values <- checked[[kind]]
      variants <- unique(values[!is.na(values)])
      # Across the choices of the kinds that other numbers depend on, a relation fits a
      # convention when some of its rows do.
      keys <- layer_key(checked)
      fits <- vapply(variants, function(v) {
        at <- !is.na(values) & values == v
        all(vapply(unique(keys[at]), function(key) any(checked$fits[at & keys == key]),
                   logical(1)))
      }, logical(1))
    }
    data.frame(variant = variants, fits = unname(fits), stringsAsFactors = FALSE,
               row.names = NULL)
  })
}
