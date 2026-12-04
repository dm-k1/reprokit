# Paired-samples t-test, written as `Pair(first, second) ~ 1` (as in t.test).
# In one line: n, the per-condition means and SDs and r between the conditions
# determine t, df, p and the CI exactly, through
#   mean_diff = M1 - M2,   SD_diff^2 = SD1^2 + SD2^2 - 2 r SD1 SD2.
# Stored in the form a paper's descriptives table reports (ADR 0009), not as the
# differences: M and SD per condition are what readers and check_*() expect.
# Precision guard: SD_diff^2 is a difference of two near-equal numbers when r is
# close to 1. Its relative error is about 1e-16 x (SD1^2 + SD2^2) / SD_diff^2,
# so when that factor exceeds 1e6 the round trip could miss 1e-8 (ADR 0005), and
# SD_diff is stored as well. This only happens for SD_diff < ~SD / 1000.

register_t_paired <- function() {
  register_handler(
    name = "t_paired",
    family = "Compare means",
    analysis = "Paired-samples t-test",
    verdict = "apa_suffices",
    needs = "n, M and SD per condition, and r between the conditions",
    catch = "r between the conditions is rarely reported; report it next to M and SD",
    lost = c("checking the distribution and outliers of the differences",
             "nonparametric or robust alternatives"),
    matches = function(x, test = NULL, ...) {
      inherits(x, "formula") && identical(test, "paired")
    },
    summarise = t_paired_summarise,
    reproduce = t_paired_reproduce,
    reported = t_paired_reported,
    disclosure = disclosure_sample_size_only,
    formula_tests = "paired",
    design = apa_design(statistic = "t", effect_size = "d", cells = 2L),
    sufficient = c("n", "m", "sd", "r"),
    # r is rough: the descriptives, t and the CI at printed precision pin it to about
    # +-0.02, not exactly (ADR 0032).
    additions = list(r = addition(
      why = "the spread of the difference scores depends on how the two conditions correlate.",
      range = t_paired_r_range
    )),
    domains = list(eta2 = c(-1, 1)),
    choices = "direction of the difference: first minus second in Pair(first, second)",
    extras = list(),
    relations = t_paired_relations,
    example = function() {
      d <- base_data("sleep")
      wide <- data.frame(drug1 = d$extra[d$group == 1], drug2 = d$extra[d$group == 2])
      list(x = Pair(drug1, drug2) ~ 1, args = list(data = wide, test = "paired"))
    }
  )
}

# Relations between reported quantities (check_reported()). m and sd hold one
# value per condition; the difference is first minus second. `mu` is the test
# value the mean difference is compared with (t only; the CI does not use it).
t_paired_relations <- function(mu = 0) {
  from_descriptives <- function(vals) {
    mean_diff <- vals$m[1] - vals$m[2]
    sd_diff <- sqrt(vals$sd[1]^2 + vals$sd[2]^2 - 2 * vals$r * vals$sd[1] * vals$sd[2])
    list(mean_diff = mean_diff, se = sd_diff / sqrt(vals$n), df = vals$n - 1)
  }
  ci_bound <- function(position) {
    function(vals, variant) {
      d <- from_descriptives(vals)
      t_ci(d$mean_diff, d$se, d$df, "two.sided", as.numeric(variant))[position]
    }
  }
  # SD_diff^2 is quadratic in sd[1] with its minimum at sd[1] = r * sd[2] (and
  # symmetrically for sd[2]), so t and the CI bounds can have an extremum inside
  # the box of the SDs. On each face of the box, evaluate there.
  at_sd_minimum_of <- function(inputs) {
    function(intervals) {
      sd_bounds <- interval_bounds(intervals$sd)
      points <- list()
      for (corner in corner_points(intervals, inputs, "t_paired")) {
        for (i in 1:2) {
          target <- corner$r * corner$sd[3L - i]
          if (isTRUE(target > sd_bounds$lower[i] && target < sd_bounds$upper[i])) {
            corner$sd[i] <- target
            points[[length(points) + 1L]] <- corner
          }
        }
      }
      points
    }
  }
  at_sd_minimum <- at_sd_minimum_of(c("n", "m", "sd", "r"))
  from <- c("n", "m", "sd", "r")
  relations <- list(
    relation("df_from_n", "n", "df", function(vals, variant) vals$n - 1,
             inverse = function(df) df + 1),
    relation("t_from_descriptives", from, "t", function(vals, variant) {
      d <- from_descriptives(vals)
      (d$mean_diff - mu) / d$se
    }, stationary = at_sd_minimum, invert = list(r = paired_r_from_t(mu))),
    relation_p_from_statistic("t"),
    relation("ci_lower_from_descriptives", from, "ci_lower", ci_bound(1L),
             variants = confidence_levels(), variant_kind = "level",
             stationary = at_sd_minimum, invert = list(r = paired_r_from_ci(1L))),
    relation("ci_upper_from_descriptives", from, "ci_upper", ci_bound(2L),
             variants = confidence_levels(), variant_kind = "level",
             stationary = at_sd_minimum, invert = list(r = paired_r_from_ci(2L))),
    # d of a paired design (Lakens, 2013), signed first minus second. How it was
    # computed is rarely declared, so none of these falsifies: a d that no
    # convention reproduces is "not reproducible". d_z and d_rm need r; d_av does
    # not, so d is checkable from M and SD alone. d_z = mean diff / SD of the
    # differences, d_rm = d_z * sqrt(2 (1 - r)) (monotone in r; in the SDs both
    # share the minimum of SD_diff, so at_sd_minimum makes them exact).
    relation("d_from_descriptives", c("m", "sd", "r"), "d", function(vals, variant) {
      sd_diff <- sqrt(vals$sd[1]^2 + vals$sd[2]^2 - 2 * vals$r * vals$sd[1] * vals$sd[2])
      d_z <- (vals$m[1] - vals$m[2]) / sd_diff
      if (variant == "d_rm") d_z * sqrt(2 * (1 - vals$r)) else d_z
    }, variants = c("d_z", "d_rm"), variant_kind = "convention", falsifies = FALSE,
    stationary = at_sd_minimum_of(c("m", "sd", "r"))),
    relation("d_av_from_descriptives", c("n", "m", "sd"), "d", function(vals, variant) {
      d_av <- (vals$m[1] - vals$m[2]) / mean(vals$sd)
      if (variant == "g_av") d_av * (1 - 3 / (4 * (vals$n - 1) - 1)) else d_av
    }, variants = c("d_av", "g_av"), variant_kind = "convention", falsifies = FALSE),
    # d_z = mean difference / SD of the differences = t / sqrt(n) when the test value is 0
    # (with another mu, t is of M_diff - mu, so it no longer gives d_z). No verdict.
    if (mu == 0) {
      relation("d_z_from_t", c("t", "n"), "d", function(vals, variant) vals$t / sqrt(vals$n),
               variants = "d_z", variant_kind = "convention", falsifies = FALSE)
    },
    relation_eta2_from_t(),
    relation_r2_from_t(),
    relation_omega2_from_t()
  )
  Filter(Negate(is.null), relations)
}

# The range of r that the APA numbers imply, from the author's summaries rounded at APA
# precision (two decimals), by check_reported(), which uses derive_implied_inputs() and
# implied_ranges(). Rounded outward to two decimals; NULL when nothing is implied.
t_paired_r_range <- function(s) {
  two <- function(x) formatC(x, format = "f", digits = 2L)
  reproduced <- t_paired_reproduce(s)
  args <- list("paired", n = as.character(s$stats$n), m = two(unname(s$stats$mean)),
               sd = two(unname(s$stats$sd)), t = two(reproduced[["t"]]),
               df = as.character(reproduced[["df"]]), mu = s$meta$mu)
  level <- formatC(s$meta$conf_level, format = "f", digits = 2L)
  if (identical(s$meta$alternative, "two.sided") && level %in% c("0.90", "0.95", "0.99")) {
    args <- c(args, list(ci_lower = two(reproduced[["ci_lower"]]),
                         ci_upper = two(reproduced[["ci_upper"]]), variants = level))
  }
  found <- do.call(check_reported, args)$implied$r
  if (is.null(found) || !isTRUE(found$feasible)) return(NULL)
  c(max(-1, floor(found$lower * 100) / 100), min(1, ceiling(found$upper * 100) / 100))
}

# The two paired columns of `Pair(first, second) ~ 1`, complete pairs.
paired_columns <- function(x, data) {
  mf <- stats::model.frame(x, data)
  pair <- mf[[1L]]
  if (ncol(mf) != 1L || !is.matrix(pair) || ncol(pair) != 2L) {
    abort_input("The formula must be `Pair(first, second) ~ 1`.")
  }
  list(first = pair[, 1L], second = pair[, 2L])
}

t_paired_summarise <- function(x, data, test, mu = 0, alternative = "two.sided",
                               conf_level = 0.95, ...) {
  alternative <- match.arg(alternative, c("two.sided", "less", "greater"))
  cols <- paired_columns(x, data)
  labels <- condition_labels(x)
  n <- length(cols$first)
  stats <- list(
    n = n,
    mean = stats::setNames(c(mean(cols$first), mean(cols$second)), labels),
    sd = stats::setNames(c(stats::sd(cols$first), stats::sd(cols$second)), labels),
    r = stats::cor(cols$first, cols$second)
  )
  sd_diff <- stats::sd(cols$first - cols$second)
  if (sum(stats$sd^2) > cancellation_limit * sd_diff^2) stats$sd_diff <- sd_diff
  list(
    stats = stats,
    meta = list(n = n, test = test, mu = mu, alternative = alternative,
                conf_level = conf_level)
  )
}

# Above this ratio (SD1^2 + SD2^2) / SD_diff^2, SD_diff is stored too.
cancellation_limit <- 1e6

# Names of the two conditions in `Pair(first, second) ~ 1`, as written.
condition_labels <- function(x) {
  args <- as.list(x[[2L]])[-1L]
  vapply(args, function(a) paste(deparse(a), collapse = ""), character(1))
}

t_paired_reproduce <- function(s) {
  n <- s$stats$n
  m <- unname(s$stats$mean)
  sd <- unname(s$stats$sd)
  r <- s$stats$r
  mean_diff <- m[1] - m[2]
  sd_diff <- if (is.null(s$stats$sd_diff)) {
    sqrt(sd[1]^2 + sd[2]^2 - 2 * r * sd[1] * sd[2])
  } else {
    s$stats$sd_diff
  }
  df <- n - 1
  se <- sd_diff / sqrt(n)
  t <- (mean_diff - s$meta$mu) / se
  ci <- t_ci(mean_diff, se, df, s$meta$alternative, s$meta$conf_level)
  c(t = t, df = df, p = t_p(t, df, s$meta$alternative),
    mean_diff = mean_diff, ci_lower = ci[1], ci_upper = ci[2])
}

t_paired_reported <- function(x, data, test, mu = 0, alternative = "two.sided",
                              conf_level = 0.95, ...) {
  cols <- paired_columns(x, data)
  r <- stats::t.test(cols$first, cols$second, paired = TRUE, mu = mu,
                     alternative = alternative, conf.level = conf_level)
  c(t = unname(r$statistic), df = unname(r$parameter), p = r$p.value,
    mean_diff = unname(r$estimate), ci_lower = r$conf.int[1], ci_upper = r$conf.int[2])
}
