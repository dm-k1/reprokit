# "r (reason)" items, one per distinct reason, joined with "; ".
with_reasons <- function(h, quantities, reasons) {
  if (length(quantities) == 0L) return("\u2014")
  reason <- unname(reasons[quantities])
  paste(vapply(unique(reason), function(why) {
    paste0(paste(display_quantities(h, quantities[reason == why]), collapse = ", "),
           " (", why, ")")
  }, character(1)), collapse = "; ")
}

# The shared reasons, with the handler's own wording where it declares one.
handler_missing_reasons <- function(h) {
  reasons <- missing_reasons()
  reasons[names(h$missing_why)] <- h$missing_why
  reasons
}

# "r (standardized beta, ...)": each covered addition with the identity that covers it.
covered_text <- function(h) {
  covered <- covered_additions(h)
  if (length(covered) == 0L) return("\u2014")
  paste0(vapply(names(covered), function(q) display_quantities(h, q), character(1)),
         " (", covered, ")", collapse = "; ")
}

list_or_dash <- function(x, sep = ", ") if (length(x) == 0L) "\u2014" else paste(x, collapse = sep)

# A handler's declared wording for a coverage column, else the generated one.
coverage_text <- function(h, column, generated) {
  if (column %in% names(h$coverage)) h$coverage[[column]] else generated
}

#' Coverage table generated from the handler registry
#'
#' One row per registered test that has an APA design, generated from the
#' registry so it always matches what the package does. Missing,
#' checkable and the choices from relations are computed; only the reasons and
#' extra choices are declared by each handler.
#'
#' @return A data frame of character columns, one row per test, grouped as the app's
#'   menus are (Compare means, Relationships, Counts) and in the same order:
#'   * `group`: the kind of test;
#'   * `test`: the analysis;
#'   * `verdict`: the tier the analysis reaches, one of [verdicts()]: `apa_suffices` when the
#'     APA numbers determine every summary the analysis needs, `apa_plus_suffices` when a
#'     number beyond them is needed (the tier is computed from the additions each handler
#'     declares, not set per test). For the goodness-of-fit test the null proportions are an
#'     addition only when they are not equal, so the tier depends on the data; the table shows
#'     the stricter case, `apa_plus_suffices`. `summaries_insufficient` for the Pearson correlation,
#'     whose result is itself a summary that no simpler one gives back;
#'   * `apa`: what APA style asks a paper to report;
#'   * `sufficient`: the quantities that determine every reported result;
#'   * `missing`: sufficient but not in APA, and not covered by an identity, each with
#'     its reason (these are the additions that make the verdict `apa_plus_suffices`);
#'   * `covered`: sufficient but not in APA, yet determined by the APA numbers through an
#'     exact identity at printed precision, each with that identity;
#'   * `checkable`: APA numbers the relations derive from `sufficient`;
#'   * `not_checkable`: APA numbers they do not reach, each with its reason;
#'   * `choices`: what the author must declare;
#'   * `extras`: the further quantities `appendix(extra = )` can add, which the stored
#'     summaries determine.
#'
#'   An empty cell shows an em dash. Handlers without a design are left out.
#' @export
#' @examples
#' coverage_table()
coverage_table <- function() {
  cols <- c("group", "test", "verdict", "apa", "sufficient", "missing", "covered", "checkable",
            "not_checkable", "choices", "extras")
  hs <- Filter(function(h) !is.null(h$design), lapply(handlers(), get_handler))
  if (length(hs) == 0L) {
    return(as.data.frame(stats::setNames(replicate(length(cols), character(), FALSE), cols)))
  }
  hs <- hs[coverage_order(vapply(hs, `[[`, character(1), "name"),
                          vapply(hs, `[[`, character(1), "family"))]
  rows <- lapply(hs, function(h) {
    data.frame(
      group = h$family,
      test = h$analysis,
      verdict = h$verdict,
      apa = list_or_dash(display_quantities(h, h$apa)),
      sufficient = coverage_text(h, "sufficient",
                                 list_or_dash(display_quantities(h, h$sufficient))),
      missing = coverage_text(h, "missing",
                              with_reasons(h, missing_quantities(h), handler_missing_reasons(h))),
      covered = covered_text(h),
      checkable = coverage_text(h, "checkable",
                                list_or_dash(display_quantities(h, checkable_quantities(h)))),
      not_checkable = with_reasons(h, unreached_quantities(h), h$not_checkable),
      choices = list_or_dash(handler_choices(h), "; "),
      extras = list_or_dash(display_quantities(h, extra_quantities(h))),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

extra_quantities <- function(h) {
  rows <- complementary_table(h)
  rows$quantity[rows$kind == "extra"]
}

#' The complementary statistics of a test
#'
#' What a paper can report beyond the APA set that `check_reported()` is able to use for
#' this test: the additions its sufficient set needs (the numbers listed under `missing` and
#' `covered` in [coverage_table()]) and its conventional extras (`extras` there). A quantity
#' no check uses is not listed, and neither is one the APA set already contains. The app builds
#' the "Complementary statistics" part of its form from this, so the form and the tables
#' cannot disagree.
#'
#' @param handler A handler name from [handlers()].
#' @param use `"check"` (default) lists what `check_reported()` can use. `"appendix"` lists the
#'   extras `appendix(extra = )` can print for this test, whether or not a check uses them.
#' @return A data frame with one row per quantity, additions first, and columns
#'   * `quantity`: the name `check_reported()` (or `appendix(extra = )`) takes;
#'   * `label`: its name as [coverage_table()] shows it;
#'   * `kind`: `"addition"` or `"extra"`;
#'   * `values`: how many numbers it takes: `"one"`, `"per_condition"` (one per group,
#'     condition or category), `"per_term"` (one per coefficient, named) or `"per_model"`
#'     (one per regression of a mediation, named by its path);
#'   * `note`: for an addition, why it helps; `NA` for an extra.
#'
#'   Zero rows when the test has none.
#' @export
#' @examples
#' complementary_stats("t_paired")
#' complementary_stats("lm_multiple")
#' complementary_stats("t_independent", use = "appendix")
complementary_stats <- function(handler, use = c("check", "appendix")) {
  use <- match.arg(use)
  if (!(is.character(handler) && length(handler) == 1L && handler %in% handlers())) {
    abort_input(
      "`handler` must be one of: ", paste0("\"", handlers(), "\"", collapse = ", "), "."
    )
  }
  h <- get_handler(handler)
  rows <- complementary_table(h)
  rows <- if (use == "appendix") {
    rows[rows$kind == "extra", , drop = FALSE]
  } else {
    rows[rows$reached & !rows$quantity %in% h$apa, , drop = FALSE]
  }
  out <- data.frame(quantity = rows$quantity, label = display_quantities(h, rows$quantity),
                    kind = rows$kind, values = rows$values, note = rows$why,
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

# Rows in the order of the app's test menus: by group, then by test within the group.
# Handlers not listed (registered later, or in tests) follow, by group and then name.
coverage_groups <- c("Compare means", "Relationships", "Counts")
coverage_handlers <- c(
  "t_independent", "t_paired", "t_one_sample", "anova_oneway", "anova_factorial",
  "cor_pearson", "lm_simple", "lm_multiple", "lm_moderation", "mediation_simple",
  "chisq_independence", "chisq_gof"
)
coverage_order <- function(names, families) {
  order(match(families, coverage_groups, nomatch = length(coverage_groups) + 1L),
        match(names, coverage_handlers, nomatch = length(coverage_handlers) + 1L),
        families, names)
}
