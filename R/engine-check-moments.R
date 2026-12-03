# Descriptive input of check_reported() for the regression family (ADR 0039): n, the mean
# and SD of every variable (the outcome included) and their correlations, as the appendix
# prints them. This file turns them into the quantities the moment relations read
# (regression-moments.R): "m:<variable>", "sd:<variable>" and "r:<a>|<b>" (the scalar "r"
# for a simple regression); the variables found are handed to the engine as `variables`.
#
# Names are the ones the appendix prints: the outcome as "<response> (outcome)" (a name that
# is not a coefficient is taken as the outcome too, when it is the only one), and for a
# mediation "<name> (X)", "<name> (M)" and "<name> (Y)". Anything that cannot be read
# unambiguously aborts: a descriptive that is silently dropped or misplaced would turn a
# correct paper into a flagged one.

outcome_tag <- " \\(outcome\\)$"
role_tag <- " \\([XMY]\\)$"

moment_source <- function(dots) {
  for (q in c("m", "sd")) {
    if (!is.null(dots[[q]])) return(dots[[q]])
  }
  dots$r
}

moment_input_names <- function(value) {
  if (is.matrix(value)) rownames(value) else names(value)
}

# Whether the numbers carry moments of the model's variables. For a regression, a lone `sd`
# or a lone scalar `r` keeps its older meaning (the SDs by coefficient, r of a simple
# regression), unless the outcome is tagged.
lm_moments_given <- function(dots) {
  r <- dots$r
  !is.null(dots$m) || any(grepl(outcome_tag, names(dots$sd))) ||
    (!is.null(r) && (is.matrix(r) || is.list(r) || length(r) > 1L))
}

# The variables of a regression and its outcome, from the names of the descriptives.
lm_roster <- function(dots, handler, terms) {
  value <- moment_source(dots)
  nm <- moment_input_names(value)
  if (is.null(nm)) {
    pair <- handler == "lm_simple" && !is.null(c(dots$m, dots$sd)) && !is.matrix(value) &&
      length(value) == 2L
    if (!pair) {
      abort_input(
        "The means, SDs and correlations need the variables' names: `m` and `sd` named ",
        "vectors (m = c(wt = \"3.22\", \"mpg (outcome)\" = \"20.09\")) and `r` a named matrix."
      )
    }
    return(list(source = c(if (length(terms) > 0L) terms[[1L]] else "x", "(response)"),
                outcome = "(response)", positional = TRUE))
  }
  tagged <- grepl(outcome_tag, nm)
  clean <- sub(outcome_tag, "", nm)
  if (anyDuplicated(clean)) abort_input("The variables' names must be distinct.")
  rest <- setdiff(clean, c(terms, "(Intercept)"))
  outcome <- if (sum(tagged) == 1L) {
    clean[tagged]
  } else if (sum(tagged) == 0L && length(rest) == 1L) {
    rest
  } else {
    abort_input(
      "Cannot tell which variable is the outcome: name it \"<name> (outcome)\", as the ",
      "appendix prints it."
    )
  }
  list(source = clean, outcome = outcome, positional = FALSE)
}

# The variables of a mediation: X, M and Y by their " (X)", " (M)", " (Y)" tags, or in that
# order when untagged.
mediation_roster <- function(dots) {
  nm <- moment_input_names(moment_source(dots))
  if (is.null(nm) || length(nm) != 3L) {
    abort_input("A mediation's means, SDs and correlations are given for three named variables, ",
                "X, M and Y (\"<name> (X)\", \"<name> (M)\", \"<name> (Y)\").")
  }
  tagged <- grepl(role_tag, nm)
  clean <- sub(role_tag, "", nm)
  if (anyDuplicated(clean)) abort_input("The variables' names must be distinct.")
  roles <- if (all(tagged)) sub("^.* \\(([XMY])\\)$", "\\1", nm) else c("X", "M", "Y")
  if (any(tagged) && !all(tagged) || !setequal(roles, c("X", "M", "Y"))) {
    abort_input("Name the variables \"<name> (X)\", \"<name> (M)\" and \"<name> (Y)\", all ",
                "three, or give them in the order X, M, Y without tags.")
  }
  list(source = clean, variables = list(x = clean[roles == "X"], m = clean[roles == "M"],
                                        y = clean[roles == "Y"]))
}

# The values of `m` or `sd`, one per variable, in the order of `source`.
moment_aligned <- function(value, what, source, strip, positional) {
  nm <- names(value)
  if (length(value) != length(source)) {
    abort_input("`", what, "` has ", length(value), " values for ", length(source),
                " variables (", paste0("'", source, "'", collapse = ", "), ").")
  }
  if (is.null(nm)) {
    if (!positional) abort_input("`", what, "` needs the variables' names.")
    return(as.list(unname(value)))
  }
  at <- match(source, strip(nm))
  if (anyNA(at)) {
    abort_input("The names of `", what, "` do not match the variables (",
                paste0("'", source, "'", collapse = ", "), ").")
  }
  as.list(unname(value)[at])
}

# Positions (row, column) of the lower triangle, row by row.
lower_positions <- function(p) {
  do.call(rbind, lapply(seq_len(p)[-1L], function(i) cbind(i, seq_len(i - 1L))))
}

reported_blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

# The correlations as the lower triangle, one value per pair, from a named matrix, a list of
# rows or a vector (row by row, with or without the diagonal).
moment_lower <- function(r, source, strip, positional) {
  p <- length(source)
  at <- lower_positions(p)
  if (is.matrix(r)) {
    if (!all(dim(r) == p)) {
      abort_input("`r` must be a ", p, " x ", p, " matrix, one row and column per variable.")
    }
    if (!is.null(rownames(r)) || !is.null(colnames(r))) {
      rows <- match(source, strip(rownames(r)))
      cols <- match(source, strip(colnames(r)))
      if (anyNA(rows) || anyNA(cols)) {
        abort_input("The row and column names of `r` do not match the variables (",
                    paste0("'", source, "'", collapse = ", "), ").")
      }
      r <- r[rows, cols, drop = FALSE]
    } else if (!positional) {
      abort_input("A matrix `r` needs row and column names, as the appendix prints them.")
    }
    low <- r[at]
    up <- r[at[, 2:1, drop = FALSE]]
    number <- function(z) suppressWarnings(as.numeric(gsub("\u2212", "-", trimws(as.character(z)))))
    both <- !reported_blank(low) & !reported_blank(up) & !is.na(number(low)) & !is.na(number(up))
    if (any(abs(number(low)[both] - number(up)[both]) > 1e-9)) {
      abort_input("`r` is not symmetric: a correlation differs above and below the diagonal.")
    }
    values <- ifelse(reported_blank(low), up, low)
    return(as.list(values))
  }
  if (is.list(r)) {
    if (length(r) == p - 1L) r <- c(list(NULL), r)
    rows_ok <- length(r) == p && all(vapply(seq_len(p)[-1L], function(i) {
      length(r[[i]]) %in% c(i - 1L, i)
    }, logical(1)))
    if (!rows_ok) {
      abort_input("`r` as a list needs one row per variable after the first, row i with the ",
                  "correlations of variable i with the variables before it.")
    }
    return(as.list(unlist(lapply(seq_len(p)[-1L], function(i) unname(r[[i]])[seq_len(i - 1L)]))))
  }
  if (!length(r) %in% c(p * (p - 1L) / 2L, p * (p + 1L) / 2L)) {
    abort_input("`r` as a vector is the lower triangle row by row: ", p * (p - 1L) / 2L,
                " correlations for ", p, " variables, not ", length(r), ".")
  }
  if (length(r) == p * (p + 1L) / 2L) r <- r[-cumsum(seq_len(p))]
  as.list(unname(r))
}

# n stays as it is; m, sd and r become "m:<v>", "sd:<v>" and "r:<a>|<b>" (`vars` the
# quantity names of the variables in the order of `source`, `spec` the model naming pairs).
moment_quantities <- function(dots, source, vars, spec, strip, positional) {
  out <- list()
  for (q in c("m", "sd")) {
    if (!is.null(dots[[q]])) {
      out[paste0(q, ":", vars)] <- moment_aligned(dots[[q]], q, source, strip, positional)
    }
  }
  if (!is.null(dots$r)) {
    at <- lower_positions(length(source))
    values <- moment_lower(dots$r, source, strip, positional)
    for (i in seq_len(nrow(at))) {
      if (!reported_blank(values[[i]])) {
        out[[moment_pair(spec, vars[[at[i, 2L]]], vars[[at[i, 1L]]])]] <- values[[i]]
      }
    }
  }
  out
}

# The moments of a regression: the quantities, the variables (predictors, with the product
# term of a moderation) and whether the product term's moments are missing.
take_lm_moments <- function(dots, handler, terms) {
  if (!lm_moments_given(dots)) return(NULL)
  roster <- lm_roster(dots, handler, terms)
  source <- roster$source
  predictors <- setdiff(source, roster$outcome)
  if (handler == "lm_simple" && length(predictors) != 1L) {
    abort_input("Simple regression has one predictor; moments were given for ",
                length(predictors), " (", paste0("'", predictors, "'", collapse = ", "), ").")
  }
  product_missing <- FALSE
  if (handler == "lm_moderation" && !any(grepl(":", predictors, fixed = TRUE))) {
    named <- setdiff(grep(":", terms, fixed = TRUE, value = TRUE), predictors)
    product <- if (length(named) == 1L) {
      named
    } else if (length(predictors) == 2L) {
      paste(predictors, collapse = ":")
    } else {
      abort_input("Name the product term among the variables (\"<x>:<z>\"), with its mean, SD ",
                  "and correlations.")
    }
    predictors <- c(predictors, product)
    product_missing <- TRUE
  }
  vars <- ifelse(source == roster$outcome, "(response)", source)
  spec <- moment_spec(predictors, "(response)", simple = handler == "lm_simple")
  list(args = moment_quantities(dots, source, vars, spec, function(x) sub(outcome_tag, "", x),
                                roster$positional),
       variables = list(x = predictors), product_missing = product_missing)
}

# The moments of a mediation: the quantities and the variables X, M and Y.
take_mediation_moments <- function(dots) {
  if (!any(c("m", "sd", "r") %in% names(dots))) return(NULL)
  roster <- mediation_roster(dots)
  v <- roster$variables
  spec <- moment_spec(c(v$x, v$m), v$y, canon = c(v$x, v$m, v$y))
  list(args = moment_quantities(dots, roster$source, roster$source, spec,
                                function(x) sub(role_tag, "", x), FALSE),
       variables = v)
}

product_missing_note <- paste(
  "The moderation's product term (X by Z) is not among the variables whose means, SDs and",
  "correlations are given, so the coefficients and R-squared cannot be recomputed from them:",
  "they stay unconfirmed. Add the product term's row to the descriptives (its mean, SD and",
  "correlations) to confirm them."
)
