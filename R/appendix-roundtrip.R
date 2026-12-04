# The appendix is checked at the precision it prints (ADR 0040).
#
# After appendix() has built its text, the numbers exactly as printed (the strings, so the
# decimals count) go through check_reported(), which asks whether they belong together within
# what rounding allows. A number that fails makes appendix() stop (`reprokit_error_roundtrip`);
# the others are summarised per number as verified, coherent (two levels) or not checkable and
# stored on the appendix (`attr(, "check")`). The app reads the same summary: nothing is
# computed twice.
#
# What is passed is only what check_reported() takes for the test (`relation_quantities()`);
# every other printed number counts as not checkable, with the reason the handler declares or,
# for the gaps check_reported() cannot take yet, a plain statement that no relation uses it.

# The calls ---------------------------------------------------------------------------------

# One call per check_reported() invocation the printed numbers need: a list of
# `list(test, args, options)`, `args` the printed strings by quantity and `options` the test
# arguments (mu, dims, p0, effect, k) and variants. A factorial ANOVA gets one call per effect.
roundtrip_calls <- function(h, s, vals, answers, extra, digits, digits_added) {
  texts <- switch(
    h$name,
    lm_simple = , lm_multiple = , lm_moderation = roundtrip_lm(h, s, answers, extra, digits),
    mediation_simple = roundtrip_mediation(h, s, extra, digits),
    anova_factorial = roundtrip_factorial(h, s, answers, extra, digits),
    chisq_independence = , chisq_gof = roundtrip_chisq(h, s, vals, answers, digits, digits_added),
    roundtrip_plain(h, s, vals, answers, extra, digits, digits_added)
  )
  usable <- relation_quantities(h)
  lapply(texts, function(call) {
    call$args <- call$args[quantity_base(names(call$args)) %in% usable]
    call$test <- roundtrip_test_name(h, answers)
    call$options$variants <- roundtrip_variants(h, answers)
    call
  })
}

# The `test` value of check_reported() that reaches this handler (the independent t test
# has two: the author's version, when known, picks one).
roundtrip_test_name <- function(h, answers) {
  tests <- check_tests()
  names_ <- names(tests)[tests == h$name]
  if (length(names_) > 1L && !is.null(answers$test) && answers$test %in% names_) {
    return(answers$test)
  }
  names_[[1L]]
}

# The author's answers that are variant codes check_reported() restricts to (an answer that
# no relation of the test knows, such as a sums of squares type, is not one).
roundtrip_variants <- function(h, answers) {
  # Rule: the regression family's R squared convention is never passed. The appendix prints
  # plain R squared and adjusted R squared on separate rows, so restricting the R squared
  # relations to the adjusted variant would make f_from_r2 un-adjust a plain value and flag
  # a correct appendix.
  regression <- h$name %in% c("lm_simple", "lm_multiple", "lm_moderation", "mediation_simple")
  # The one-way ANOVA with omega squared as its convention prints eta squared next to it:
  # restricting the eta squared relation to omega squared would flag the correct eta squared.
  no_convention <- regression ||
    (identical(h$name, "anova_oneway") && identical(unname(answers$convention), "omega2"))
  kinds <- c("tail", "level", if (!no_convention) "convention")
  codes <- unlist(answers[kinds])
  codes <- codes[!is.na(codes)]
  # Only the independent t test restricts to its version (Student or Welch): the other
  # `test` answers (a sums of squares type, the chi-squared statistic) are not variants the
  # check offers.
  if (identical(h$name, "t_independent") && length(answers$test) == 1L &&
        !is.na(answers$test)) {
    codes <- c(codes, answers$test)
  }
  known <- unique(unlist(lapply(h$relations, `[[`, "variants")))
  codes <- intersect(unname(codes), known)
  if (length(codes) == 0L) NULL else codes
}

# A test with one result in block A (the t tests, correlation, one-way ANOVA): the
# conditions' n, M and SD, the result row, the added numbers and the extras.
roundtrip_plain <- function(h, s, vals, answers, extra, digits, digits_added) {
  args <- list()
  per_cell <- appendix_cells_text(vals, digits)
  for (q in c("n", "m", "sd")) args[[q]] <- per_cell[[q]]
  args <- utils::modifyList(args, appendix_result_text(h, vals, answers, digits))
  for (q in missing_quantities(h)) {
    text <- appendix_added_text(vals, q, digits_added)
    if (!is.null(text)) args[[q]] <- text
  }
  args <- roundtrip_extras(h, s, answers, extra, digits, args)
  list(list(args = args, options = roundtrip_options(h, s)))
}

# Extras: one printed number per quantity, unless block A already printed the quantity.
roundtrip_extras <- function(h, s, answers, extra, digits, args) {
  for (q in extra) {
    text <- appendix_extra_text(h$extras[[q]], s, answers, digits)
    if (!is.null(text) && is.null(args[[q]]) && is.null(names(text))) args[[q]] <- unname(text)
  }
  args
}

# The test arguments the analysis was run with.
roundtrip_options <- function(h, s) {
  options <- list()
  if (!is.null(s$meta$mu) && "mu" %in% h$test_args) options$mu <- s$meta$mu
  options
}

# A regression: b, SE, t and p per coefficient, the model's R squared, F, df and p, the
# variables' SD and M (and n) and, for a simple regression, the correlation of the two. The
# intercept's row is not passed for a simple regression: its relations take the slope only.
roundtrip_lm <- function(h, s, answers, extra, digits) {
  x <- lm_table_text(s, digits)
  simple <- identical(h$name, "lm_simple")
  # A simple regression is checked on its slope: one unnamed value per coefficient quantity.
  slope <- function(v) if (simple) unname(v[setdiff(names(v), "(Intercept)")]) else v
  args <- list(b = slope(x$b), se = slope(x$se), t = slope(x$t), p = slope(x$p), df2 = x$df)
  model <- lm_model_text(s, digits)
  if (!is.null(model)) args[names(model)] <- model
  args$n <- as.character(s$stats$n)
  args$sd <- stats::setNames(x$sd, x$vars)
  if (!simple) {
    # The printed means and correlation matrix as well: every printed element is passed.
    args$m <- stats::setNames(x$m, x$vars)
    args$r <- structure(x$cors, dimnames = list(x$vars, x$vars))
  }
  if (simple) {
    predictor <- setdiff(x$terms, "(Intercept)")
    args$sd <- unname(x$sd[match(c(predictor, "(response)"), x$vars)])
    args$m <- unname(x$m[match(c(predictor, "(response)"), x$vars)])
    args$r <- x$cors[match(predictor, x$vars), match("(response)", x$vars)]
  }
  if ("beta" %in% extra) {
    beta <- appendix_extra_text(h$extras$beta, s, answers, digits)
    if (!is.null(beta)) args$beta <- if (simple) unname(beta) else beta
  }
  list(list(args = args, options = list()))
}

# A simple mediation: the four paths, n, the indirect effect, and the extras' R squared and F
# of the three regressions behind the paths.
roundtrip_mediation <- function(h, s, extra, digits) {
  x <- mediation_table_text(s, digits)
  args <- list(b = x$b, se = x$se, t = x$t, p = x$p, df = x$df, n = as.character(s$stats$n),
               indirect = x$indirect, m = stats::setNames(x$m, x$vars),
               sd = stats::setNames(x$sd, x$vars),
               r = structure(x$cors, dimnames = list(x$vars, x$vars)))
  models <- c("a", "b", "c")
  for (q in intersect(extra, c("r2", "f"))) {
    text <- appendix_extra_text(h$extras[[q]], s, list(), digits)
    if (!is.null(text)) args[[q]] <- stats::setNames(unname(text), models)
  }
  list(list(args = args, options = list()))
}

# A factorial ANOVA: the cells as matrices, and each effect's F, df, p and declared effect size.
roundtrip_factorial <- function(h, s, answers, extra, digits) {
  dims <- s$meta$dims
  cells <- list(n = as.character(s$stats$n),
                m = appendix_number(s$stats$mean, digits),
                sd = appendix_number(s$stats$sd, digits))
  cells <- lapply(cells, function(v) matrix(v, nrow = dims[1L]))
  effects <- factorial_effect_text(s, answers, digits)
  effects <- Filter(Negate(is.null), effects)
  lapply(names(effects), function(effect) {
    e <- effects[[effect]]
    args <- c(cells, list(f = e$f, df1 = e$df1, df2 = e$df2, p = e$p))
    if (!is.null(e$size)) args[[answers$convention]] <- e$size
    list(args = args, options = list(effect = effect, dims = dims), effect = effect)
  })
}

# A chi-squared test: the table (a matrix for independence), chi-squared, df, p, N, V and, for
# goodness of fit with unequal H0 proportions, the proportions as printed.
roundtrip_chisq <- function(h, s, vals, answers, digits, digits_added) {
  n <- as.character(s$stats$n)
  dims <- s$meta$dims
  args <- list(n = if (length(dims) == 2L) matrix(n, nrow = dims[1L]) else n)
  args <- utils::modifyList(args, appendix_result_text(h, vals, answers, digits))
  options <- list()
  if (identical(h$name, "chisq_gof")) {
    options$dims <- length(n)
    text <- appendix_added_text(vals, "p0", digits_added)
    if (!is.null(text)) {
      p0 <- as.numeric(text)
      if (abs(sum(p0) - 1) < 1e-8) {
        options$p0 <- p0
      } else {
        # Printed proportions that do not sum to 1 cannot be given to check_reported(), and
        # what depends on them cannot be checked: say so rather than check something else.
        args[c("chisq", "p", "v")] <- NULL
        options$p0_unusable <- TRUE
      }
    }
  }
  list(list(args = args, options = options))
}

# Running the calls ----------------------------------------------------------------------------

run_roundtrip_call <- function(call) {
  options <- call$options
  options$p0_unusable <- NULL
  variants <- options$variants
  options$variants <- NULL
  tryCatch(
    do.call(check_reported, c(list(test = call$test), call$args, options,
                              list(variants = variants))),
    error = identity
  )
}

# The per-number summary of the check results: one row per printed number with its status
# (verified, coherent with the descriptives, coherent with the results, inconsistent, not
# reproducible or not checkable) and, for a number that is not checkable, the reason. `extra`
# limits the registry's printed set to the extras asked for.
roundtrip_summary <- function(h, calls, results, extra) {
  rank <- c(inconsistent = 6L, "not reproducible" = 5L, verified = 4L,
            "coherent with the descriptives" = 3L, "coherent with the results" = 2L,
            unconfirmed = 1L, "not checkable" = 0L)
  rows <- list()
  for (i in seq_along(calls)) {
    res <- results[[i]]
    if (inherits(res, "error")) {
      rows[[length(rows) + 1L]] <- data.frame(
        quantity = "(the call itself)", printed = "", status = "inconsistent",
        detail = conditionMessage(res), stringsAsFactors = FALSE
      )
      next
    }
    nums <- res$numbers
    per_effect <- !is.null(calls[[i]]$effect)
    label <- nums$quantity
    if (per_effect) {
      effect_bound <- quantity_base(label) %in%
        c("f", "df1", "df2", "p", "partial_eta2", "partial_omega2")
      label[effect_bound] <- paste0(label[effect_bound], " (", calls[[i]]$effect, ")")
    }
    rows[[length(rows) + 1L]] <- data.frame(
      quantity = label, printed = as.character(unlist(nums$reported)),
      status = nums$status,
      detail = if ("checked_against" %in% names(nums)) as.character(nums$checked_against) else "",
      stringsAsFactors = FALSE
    )
  }
  numbers <- do.call(rbind, rows)
  # The same number in several calls (the cells of a factorial ANOVA): keep its best verdict.
  numbers <- numbers[order(-rank[numbers$status]), , drop = FALSE]
  numbers <- numbers[!duplicated(numbers$quantity), , drop = FALSE]
  numbers <- numbers[order(match(numbers$quantity, unique(unlist(lapply(calls, function(cl) {
    names(cl$args)
  }))))), , drop = FALSE]
  numbers$reason <- NA_character_
  open <- numbers$status %in% c("unconfirmed", "not checkable")
  numbers$reason[open] <- vapply(quantity_base(numbers$quantity[open]), function(q) {
    declared_reason(h, q)
  }, character(1))
  numbers$status[open] <- "not checkable"
  gaps <- roundtrip_not_passed(h, extra)
  if (length(gaps) > 0L) {
    numbers <- rbind(numbers, data.frame(
      quantity = gaps, printed = "", status = "not checkable",
      detail = "", reason = vapply(gaps, declared_reason, character(1), h = h),
      stringsAsFactors = FALSE
    ))
  }
  rownames(numbers) <- NULL
  numbers
}

# The reason a printed number is not checkable: the handler's own, or the plain statement that
# no relation takes it yet (the gaps check_reported() cannot take).
declared_reason <- function(h, q) {
  if (q %in% names(h$not_checkable)) return(unname(h$not_checkable[[q]]))
  if (q %in% relation_quantities(h)) {
    # Passed, but the relations that use it need numbers the appendix does not print (the SDs
    # of a regression feed the standardized coefficients and r; a mediation's R squared and F
    # need the models' df).
    return("the relations that use it need numbers this appendix does not print")
  }
  "no check_reported() relation takes it with the numbers printed"
}

# What the appendix prints that check_reported() does not take for this test: the registry's
# printed set (APA numbers, additions and the extras asked for) without the quantities some
# relation uses, plus the handler's declared ones that the appendix mentions.
roundtrip_not_passed <- function(h, extra) {
  printed <- unique(c(h$apa, names(h$additions), extra))
  unique(c(setdiff(printed, relation_quantities(h)), names(h$not_checkable)))
}

# The verdict ---------------------------------------------------------------------------------

# Check the printed numbers; return the summary or stop with `reprokit_error_roundtrip`.
appendix_roundtrip <- function(h, s, vals, answers, extra, digits, digits_added) {
  calls <- roundtrip_calls(h, s, vals, answers, extra, digits, digits_added)
  results <- lapply(calls, run_roundtrip_call)
  numbers <- roundtrip_summary(h, calls, results, extra)
  failed <- numbers[numbers$status %in% c("inconsistent", "not reproducible"), , drop = FALSE]
  if (nrow(failed) > 0L) abort_roundtrip(h, failed, digits, digits_added)
  structure(list(numbers = numbers, calls = calls), class = "reprokit_roundtrip")
}

# Neutral wording: the numbers do not add up, which is first a matter of the input, not a
# claim about reprokit. The last line invites a report when the author thinks it is a bug.
abort_roundtrip <- function(h, failed, digits, digits_added) {
  lines <- paste0("- ", failed$quantity, " = ", failed$printed,
                  ifelse(nzchar(failed$detail), paste0(" (", failed$detail, ")"), ""))
  msg <- paste0(
    "Something does not add up in the numbers this appendix would print, so no appendix was ",
    "written.\n", paste(lines, collapse = "\n"), "\n",
    "Please look at the input first: the numbers may not belong to the same analysis, or too ",
    "few digits are printed for them to agree (`digits` is ", digits, ", `digits_added` is ",
    digits_added, "). If you think this is a bug, please report it."
  )
  cnd <- structure(
    class = c("reprokit_error_roundtrip", "reprokit_error", "error", "condition"),
    list(message = msg, call = sys.call(-1), numbers = failed)
  )
  stop(cnd)
}

# The appendix text ---------------------------------------------------------------------------

# The section that tells the reader the appendix passed, with the runnable calls.
appendix_block_check <- function(check, digits, digits_added) {
  status <- table(factor(check$numbers$status, c("verified", "coherent with the descriptives",
                                                 "coherent with the results", "not checkable")))
  counts <- paste0(status, " ", names(status), collapse = ", ")
  c("### Check at the printed precision", "",
    paste0("These numbers passed reprokit's `check_reported()` at the precision printed above (",
           counts, "). The call below runs the same check on the printed values."), "",
    "```r", unlist(lapply(check$calls, roundtrip_call_text)), "```", "")
}

# One call as runnable R: each printed value is a string, so the decimals count.
roundtrip_call_text <- function(call) {
  value <- function(v) {
    if (is.matrix(v)) {
      return(paste0("matrix(", deparse1(as.vector(v)), ", nrow = ", nrow(v), ")"))
    }
    deparse1(v)
  }
  args <- vapply(names(call$args), function(q) {
    paste0("  ", if (make.names(q) == q) q else paste0("`", q, "`"), " = ", value(call$args[[q]]))
  }, character(1))
  o <- call$options
  options <- c(
    if (!is.null(o$mu)) paste0("  mu = ", o$mu),
    if (!is.null(o$dims)) paste0("  dims = ", deparse1(o$dims)),
    if (!is.null(o$p0)) paste0("  p0 = ", deparse1(o$p0)),
    if (!is.null(o$effect)) paste0("  effect = ", deparse1(o$effect)),
    if (!is.null(o$variants)) paste0("  variants = ", deparse1(o$variants))
  )
  lines <- c(paste0("  test = ", deparse1(call$test)), unname(args), options)
  c("check_reported(", paste0(lines, c(rep(",", length(lines) - 1L), "")), ")")
}
