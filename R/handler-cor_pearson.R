# Pearson correlation test, written as `~ x + y` (as in cor.test).
# In one line: r is the result, and no summary statistic simpler than r gives it back, so
# summaries cannot reproduce it. The verdict is summaries_insufficient: nothing is stored and
# appendix() refuses. check_reported() still checks r, t, df, p and the Fisher-z CI against
# each other (coherence only; never "verified", because everything rests on r).

cor_pearson_reason <- paste0(
  "r cannot be computed from summary statistics; reproducing it needs the raw data. ",
  "n and r give t, p and the confidence interval, but r itself can only be reported, ",
  "not reproduced."
)

register_cor_pearson <- function() {
  register_handler(
    name = "cor_pearson",
    family = "Relationships",
    analysis = "Pearson correlation test",
    verdict = "summaries_insufficient",
    needs = "the raw data (r itself cannot be reproduced from summaries)",
    lost = c("recomputing r itself: it can only be reported, not reproduced",
             "checking the scatterplot for outliers and non-linearity",
             "Spearman, Kendall or robust alternatives"),
    matches = function(x, test = NULL, ...) {
      inherits(x, "formula") && identical(test, "pearson")
    },
    triage = function(x, ..., threshold) {
      list(verdict = "summaries_insufficient", reason = cor_pearson_reason)
    },
    reported = cor_pearson_reported,
    formula_tests = "pearson",
    design = apa_design(statistic = "r", effect_size = "r", cells = 2L),
    sufficient = c("n", "r"),
    not_checkable = c(m = "r does not depend on them", sd = "r does not depend on them"),
    # For a correlation the shared variance is r squared, lower case.
    labels = c(r2 = "r\u00b2"),
    relations = cor_pearson_relations(),
    example = function() {
      list(x = ~ mpg + wt, args = list(data = base_data("mtcars"), test = "pearson"))
    }
  )
}

# Relations between reported quantities (check_reported()). The CI is the
# Fisher-z interval; the confidence level is the variant (90, 95 or 99%).
cor_pearson_relations <- function() {
  fisher_bound <- function(sign) {
    function(vals, variant) {
      # The Fisher interval needs n > 3; below that it does not apply.
      if (vals$n <= 3) return(NaN)
      z_crit <- stats::qnorm(1 - (1 - as.numeric(variant)) / 2)
      tanh(atanh(vals$r) + sign * z_crit / sqrt(vals$n - 3))
    }
  }
  list(
    relation("df_from_n", "n", "df", function(vals, variant) vals$n - 2,
             inverse = function(df) df + 2),
    relation("t_from_r", c("r", "n"), "t", function(vals, variant) {
      vals$r * sqrt(vals$n - 2) / sqrt(1 - vals$r^2)
    }, invert = list(r = correlation_r_from_t())),
    relation_p_from_statistic("t"),
    # r squared is r squared. Its minimum is 0 when the rounding box of r straddles it, which
    # the corners miss, so the exact range is given.
    relation("r2_from_r", "r", "r2", function(vals, variant) vals$r^2,
             range = function(intervals, variant) {
               bounds <- interval_bounds(intervals$r)
               lowest <- if (bounds$lower < 0 && bounds$upper > 0) {
                 0
               } else {
                 min(bounds$lower^2, bounds$upper^2)
               }
               c(lower = lowest, upper = max(bounds$lower^2, bounds$upper^2))
             }),
    # Adjusted R squared of the simple regression of one variable on the other (Wherry).
    relation("adj_r2_from_r2", c("r2", "n"), "adj_r2", function(vals, variant) {
      1 - (1 - vals$r2) * (vals$n - 1) / (vals$n - 2)
    }),
    relation("ci_lower_from_r", c("r", "n"), "ci_lower", fisher_bound(-1),
             variants = confidence_levels(), variant_kind = "level",
             invert = list(r = correlation_r_from_ci(-1))),
    relation("ci_upper_from_r", c("r", "n"), "ci_upper", fisher_bound(1),
             variants = confidence_levels(), variant_kind = "level",
             invert = list(r = correlation_r_from_ci(1)))
  )
}

# The two columns of `~ x + y`, complete cases.
pearson_columns <- function(x, data) {
  mf <- stats::model.frame(x, data)
  if (length(x) != 2L || ncol(mf) != 2L) {
    abort_input("The formula must be `~ x + y`.")
  }
  list(x = mf[[1L]], y = mf[[2L]])
}

cor_pearson_reported <- function(x, data, test, alternative = "two.sided", conf_level = 0.95,
                                 ...) {
  cols <- pearson_columns(x, data)
  r <- stats::cor.test(cols$x, cols$y, method = "pearson", alternative = alternative,
                       conf.level = conf_level)
  c(r = unname(r$estimate), t = unname(r$statistic), df = unname(r$parameter),
    p = r$p.value, ci_lower = r$conf.int[1], ci_upper = r$conf.int[2])
}
