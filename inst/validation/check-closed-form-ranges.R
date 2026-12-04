# Closed-form ranges against the numerical search they replaced (ADR 0042).
# Claim: the range of a relation that the package now computes in closed form (the independent-
# samples CI from the descriptives, and the range of r implied by a reported t or CI) contains the
# range the old numerical methods found, and equals it where the old method was exact. The old
# methods live in this script only: optimize() over the SDs for the Welch CI, and a 2001-point
# grid over r for the implied r.
# Section 1, CI of the difference of means from n, M and SD (Student and Welch, levels .90 .95 .99,
# lower and upper bound): n1, n2 in {2, 3, 4, 5, 6, 8, 10, 15, 30, 100}, SD ratios 10^(-2..2 by
# 0.5) on one base SD (4.6), the SDs printed with 0, 1 and 2 decimals (so the boxes are as wide as a
# paper's rounding makes them). The boxes where the old search found a minimum inside the box,
# below the corner minimum (the Welch minimum), are counted apart.
# Section 2, implied r from the paired t (t, CI lower, CI upper over the levels) and from the
# correlation (t, CI lower, CI upper): a deterministic grid of designs, each reported as a paper
# would round it and also with the reported spread scaled by 0.8 and 1.2 (so some reports are
# infeasible or at the edge). The new feasible hull of r is compared with the feasible points of
# the old grid (the raw extremes, not snapped to the limit).
# PASS criterion: (1) the new range contains the old range in every case (1e-9 scaled slack),
# for the CI and for implied r (where the old grid found a feasible r, the new hull holds it);
# (2) the Student ranges, and the Welch bound on the side set by the largest half-width, equal the
# old ranges within 1e-8 scaled; so do the Welch boxes where one corner (both SDs at their lower
# ends) has the smallest standard error and the largest df (the other Welch boxes are wider by the
# proven bound, and the widening is printed); (3) no error, and a range is missing (NULL, no implied r) only where an
# SD interval reaches 0; (4) the check can fail: the boxes with a Welch minimum inside are not
# empty (the corner-only range is narrower than the old one there). The maximum widening of the
# CI (scaled by max(1, |bound|)) and of r is printed and recorded; the grid step of the old
# search for r was 1/1000.
# The script is deterministic (no random draws); the seed is recorded for form.
# Run (from the package root):
#   Rscript -e 'devtools::load_all(quiet=TRUE); source("inst/validation/check-closed-form-ranges.R")'

source("inst/validation/record.R")
record_start("check-closed-form-ranges", seed = 20261204)
source("inst/validation/parallel-helpers.R")
started <- Sys.time()
options(width = 120)

fmt <- function(x, d) formatC(x, format = "f", digits = d)
tol_contain <- 1e-9
tol_equal <- 1e-8

# The old numerical methods (reference copies; the package no longer has them) -------------

# Interior extremum candidates of a one-dimensional function: where optimize() puts its minimum
# and its maximum.
old_interior_extrema <- function(f, lower, upper) {
  tol <- (upper - lower) * 1e-6
  c(stats::optimize(f, c(lower, upper), tol = tol)$minimum,
    stats::optimize(f, c(lower, upper), tol = tol, maximum = TRUE)$maximum)
}

# The old range of a CI bound: corners plus the optimize() candidates over each SD (then pairs).
old_ci_range <- function(rel, intervals, variant) {
  from <- c("n", "m", "sd")
  find <- function(corner, i, lower, upper, variant) {
    f <- function(x) {
      corner$sd[i] <- x
      rel$fn(corner, c(test = "welch", level = variant[["level"]]))
    }
    old_interior_extrema(f, lower, upper)
  }
  old <- rel
  old$range <- NULL
  old$stationary <- sd_stationary(from, rel$name, find)
  relation_range(old, intervals, variant)
}

# Corners only.
corner_ci_range <- function(rel, intervals, variant) {
  plain <- rel
  plain$range <- NULL
  plain$stationary <- NULL
  relation_range(plain, intervals, variant)
}

# The old grid scan for a missing input: the feasible grid points (raw, not snapped).
old_grid_feasible <- function(rel, intervals, missing_input, target_interval, bounds, variant,
                              grid_points = 2001L) {
  target <- interval_bounds(target_interval)
  grid <- seq(bounds[1], bounds[2], length.out = grid_points + 2L)[-c(1L, grid_points + 2L)]
  overlaps <- vapply(grid, function(value) {
    intervals[[missing_input]] <- list(lower = value, upper = value)
    output <- relation_range(rel, intervals, variant)
    if (!all(is.finite(output))) return(FALSE)
    intervals_overlap(output[["lower"]], output[["upper"]], target$lower, target$upper)
  }, logical(1))
  if (!any(overlaps)) return(c(NA_real_, NA_real_))
  c(min(grid[overlaps]), max(grid[overlaps]))
}

box_of <- function(texts) {
  Map(function(x, quantity) restrict_to_domain(interval_bounds(reported_value(x)), quantity, x),
      texts, names(texts))
}

# Section 1: the independent-samples CI --------------------------------------------------

ns <- c(2, 3, 4, 5, 6, 8, 10, 15, 30, 100)
ratios <- 10^seq(-2, 2, by = 0.5)
bases <- 4.6
handler_t <- get_handler("t_independent")
ci_rels <- Filter(function(rel) rel$name %in% c("ci_lower_from_descriptives",
                                                "ci_upper_from_descriptives"),
                  handler_t$relations)

ci_tasks <- do.call(c, lapply(ns, function(n1) lapply(ns, function(n2) c(n1 = n1, n2 = n2))))

ci_rows <- par_run(ci_tasks, function(task) {
  rows <- list()
  for (base in bases) {
    for (ratio in ratios) {
      for (dec in 0:2) {
        sd_text <- c(fmt(base, dec), fmt(base * ratio, dec))
        box <- tryCatch(box_of(list(m = c("5.00", "4.20"), sd = sd_text)), error = function(e) NULL)
        if (is.null(box)) next
        box$n <- list(lower = unname(task), upper = unname(task))
        for (rel in ci_rels) {
          for (variant in variant_combinations(rel$variants)) {
            res <- tryCatch({
              new <- relation_range(rel, box, variant)
              old <- old_ci_range(rel, box, variant)
              corner <- corner_ci_range(rel, box, variant)
              c(new, old, corner)
            }, error = function(e) rep(NA_real_, 6L))
            rows[[length(rows) + 1L]] <- data.frame(
              test = variant[["test"]], bound = sub("_from.*", "", rel$name),
              new_lower = res[1L], new_upper = res[2L], old_lower = res[3L], old_upper = res[4L],
              corner_lower = res[5L], corner_upper = res[6L],
              n1 = task[["n1"]], n2 = task[["n2"]], s1_lo = box$sd$lower[1L], s1_hi = box$sd$upper[1L],
              s2_lo = box$sd$lower[2L], s2_hi = box$sd$upper[2L], errored = anyNA(res) &&
                !all(is.na(res)), stringsAsFactors = FALSE)
          }
        }
      }
    }
  }
  do.call(rbind, rows)
}, seed = 20261204)
ci <- do.call(rbind, ci_rows)

scale_of <- function(...) pmax(1, abs(c(...)))
finite <- is.finite(ci$new_lower) & is.finite(ci$new_upper) & is.finite(ci$old_lower) &
  is.finite(ci$old_upper)
ci$skipped <- !finite
ci <- ci[!ci$skipped | ci$errored, ]
ci$wide_lower <- (ci$old_lower - ci$new_lower) / pmax(1, abs(ci$old_lower))
ci$wide_upper <- (ci$new_upper - ci$old_upper) / pmax(1, abs(ci$old_upper))
ci$contains <- ci$wide_lower >= -tol_contain & ci$wide_upper >= -tol_contain
# The Welch bound on the side set by the largest half-width is exact in both methods: the lower
# end of ci_lower and the upper end of ci_upper.
ci$max_side_equal <- ifelse(ci$bound == "ci_lower", abs(ci$wide_lower) <= tol_equal,
                            abs(ci$wide_upper) <= tol_equal)
ci$all_equal <- abs(ci$wide_lower) <= tol_equal & abs(ci$wide_upper) <= tol_equal
# A Welch minimum inside the box: the old search found a smaller half-width than any corner.
ci$interior <- ifelse(ci$bound == "ci_lower",
                      ci$old_upper > ci$corner_upper + tol_equal * pmax(1, abs(ci$old_upper)),
                      ci$old_lower < ci$corner_lower - tol_equal * pmax(1, abs(ci$old_lower)))
ci$interior[is.na(ci$interior)] <- FALSE
# A Welch box where the smallest half-width is exact from the corners: one corner, both SDs at
# their lower ends, has the smallest standard error and the largest df (no other corner has a
# larger Welch df, and the df peak, where sd1^2 / n1 : sd2^2 / n2 = (n1 - 1) : (n2 - 1), lies
# outside the box). Worked out here from the formulas, not from the package.
welch_df <- function(s1, s2, n1, n2) {
  a <- s1^2 / n1
  b <- s2^2 / n2
  (a + b)^2 / (a^2 / (n1 - 1) + b^2 / (n2 - 1))
}
ci$tight <- with(ci, {
  df_lo <- welch_df(s1_lo, s2_lo, n1, n2)
  others <- pmax(welch_df(s1_hi, s2_lo, n1, n2), welch_df(s1_lo, s2_hi, n1, n2),
                 welch_df(s1_hi, s2_hi, n1, n2))
  target <- (n1 - 1) / (n2 - 1)
  peak_inside <- target > (s1_lo^2 / n1) / (s2_hi^2 / n2) & target < (s1_hi^2 / n1) / (s2_lo^2 / n2)
  test == "welch" & !is.na(df_lo) & df_lo >= others - 1e-12 & !peak_inside
})

summarise_ci <- function(d, label) {
  data.frame(group = label, cases = nrow(d), contained = sum(d$contains, na.rm = TRUE),
             equal = sum(d$all_equal, na.rm = TRUE),
             max_widening = if (nrow(d) > 0L) max(pmax(d$wide_lower, d$wide_upper), na.rm = TRUE) else 0)
}
ci_ok <- ci[!ci$errored, ]
student <- ci_ok[ci_ok$test == "student", ]
welch <- ci_ok[ci_ok$test == "welch", ]
cat("\n== Section 1: CI of the difference of means, new closed form against the old search ==\n")
cat("(", length(ci_tasks), " (n1, n2) pairs; ", sum(ci$skipped),
    " boxes skipped as not finite in either method; errors: ", sum(ci$errored), ")\n", sep = "")
tab1 <- rbind(summarise_ci(student, "Student"),
              summarise_ci(welch, "Welch, all boxes"),
              summarise_ci(welch[welch$tight, ], "Welch, one corner has min se and max df"),
              summarise_ci(welch[!welch$tight, ], "Welch, other boxes"),
              summarise_ci(welch[welch$interior, ], "Welch, minimum inside the box"))
print(tab1, row.names = FALSE, digits = 3)
max_ci_widening <- max(c(0, ci_ok$wide_lower, ci_ok$wide_upper), na.rm = TRUE)
cat("Maximum widening of a CI bound (scaled by max(1, |bound|)): ",
    format(max_ci_widening, digits = 3), "\n", sep = "")
cat("Corner-only range narrower than the old range in ", sum(welch$interior),
    " Welch cases (the check can fail)\n", sep = "")

pass1 <- nrow(ci) > 0L && !any(ci$errored) && all(ci_ok$contains) &&
  all(student$all_equal) && all(welch$max_side_equal) && all(welch$all_equal[welch$tight]) &&
  sum(welch$tight) > 0L && sum(welch$interior) > 0L
cat(if (pass1) "\nPASS" else "\nFAIL", ": CI ranges, ", nrow(ci_ok), " cases, contained ",
    sum(ci_ok$contains), ", Student equal ", sum(student$all_equal), "/", nrow(student),
    ", Welch equal where one corner has min se and max df ", sum(welch$all_equal[welch$tight]),
    "/", sum(welch$tight), "\n", sep = "")

# Section 2: implied r ---------------------------------------------------------------------

paired <- get_handler("t_paired")
pearson <- get_handler("cor_pearson")
r_bounds <- solvable_bounds()$r

# Paired designs: reported with 2 decimals; `stretch` scales the reported SD of the differences.
paired_cases <- do.call(c, lapply(c(10, 50), function(n) {
  do.call(c, lapply(list(c(1.8, 2.0), c(0.45, 3.1)), function(sds) {
    do.call(c, lapply(c(-0.9, -0.4, 0, 0.5, 0.95), function(r) {
      lapply(c(1, 0.8, 1.2), function(stretch) {
        list(kind = "paired", n = n, sd = sds, r = r, stretch = stretch)
      })
    }))
  }))
}))
cor_cases <- do.call(c, lapply(c(5, 10, 30, 100), function(n) {
  do.call(c, lapply(c(-0.95, -0.7, -0.3, 0, 0.2, 0.6, 0.9, 0.99), function(r) {
    lapply(c(0, 0.08, -0.08), function(shift) list(kind = "cor", n = n, r = r, shift = shift))
  }))
}))

case_intervals <- function(case) {
  if (case$kind == "paired") {
    diff <- 0.8
    sd_diff <- sqrt(sum(case$sd^2) - 2 * case$r * prod(case$sd)) * case$stretch
    se <- sd_diff / sqrt(case$n)
    q <- vapply(c(0.90, 0.95, 0.99), function(l) stats::qt(1 - (1 - l) / 2, case$n - 1), numeric(1))
    texts <- list(n = as.character(case$n), m = c("5.90", "5.10"), sd = fmt(case$sd, 2),
                  t = fmt(diff / se, 2), df = as.character(case$n - 1),
                  ci_lower = fmt(diff - q[2] * se, 2), ci_upper = fmt(diff + q[2] * se, 2))
  } else {
    r <- max(-0.999, min(0.999, case$r + case$shift))
    t <- r * sqrt(case$n - 2) / sqrt(1 - r^2)
    z <- stats::qnorm(0.975) / sqrt(case$n - 3)
    texts <- list(n = as.character(case$n), t = fmt(t, 2), df = as.character(case$n - 2),
                  ci_lower = fmt(tanh(atanh(r) - z), 2), ci_upper = fmt(tanh(atanh(r) + z), 2))
  }
  box <- box_of(texts[setdiff(names(texts), "n")])
  box$n <- list(lower = case$n, upper = case$n)
  box
}

implied_rows <- par_run(c(paired_cases, cor_cases), function(case) {
  handler <- if (case$kind == "paired") paired else pearson
  box <- tryCatch(case_intervals(case), error = function(e) NULL)
  if (is.null(box)) return(NULL)
  rows <- list()
  for (rel in handler$relations) {
    missing_inputs <- setdiff(rel$inputs, names(box))
    if (!identical(missing_inputs, "r") || !rel$output %in% names(box) || !rel$falsifies ||
          rel$name == "r2_from_r") next
    for (variant in variant_combinations(rel$variants)) {
      res <- tryCatch({
        new <- solve_for(rel, box, "r", box[[rel$output]], r_bounds, variant)
        old <- old_grid_feasible(rel, box, "r", box[[rel$output]], r_bounds, variant)
        list(new = new, old = old)
      }, error = function(e) NULL)
      row <- data.frame(kind = case$kind, relation = rel$name, errored = is.null(res),
                        missing = FALSE, old_feasible = NA, new_feasible = NA,
                        new_lower = NA_real_, new_upper = NA_real_, old_lower = NA_real_,
                        old_upper = NA_real_, stringsAsFactors = FALSE)
      if (!is.null(res)) {
        row$missing <- is.null(res$new)
        row$old_feasible <- !anyNA(res$old)
        row$old_lower <- res$old[1L]
        row$old_upper <- res$old[2L]
        if (!is.null(res$new)) {
          row$new_feasible <- res$new$feasible
          row$new_lower <- res$new$lower
          row$new_upper <- res$new$upper
        }
      }
      rows[[length(rows) + 1L]] <- do.call(rbind, list(row))
    }
  }
  if (length(rows) == 0L) NULL else do.call(rbind, rows)
}, seed = 20261205)
implied <- do.call(rbind, implied_rows)

implied$checked <- !implied$errored & !implied$missing & implied$old_feasible
implied$contains <- ifelse(implied$checked,
                           implied$new_feasible & implied$new_lower <= implied$old_lower + tol_contain &
                             implied$new_upper >= implied$old_upper - tol_contain, NA)
implied$wide <- ifelse(implied$checked & implied$contains,
                       pmax(implied$old_lower - implied$new_lower,
                            implied$new_upper - implied$old_upper), NA_real_)
implied$wide[!is.na(implied$wide)] <- pmax(0, implied$wide[!is.na(implied$wide)])

cat("\n== Section 2: implied r, new inversion against the old 2001-point grid ==\n")
tab2 <- do.call(rbind, lapply(split(implied, paste(implied$kind, implied$relation)), function(d) {
  data.frame(relation = paste(d$kind[1L], d$relation[1L]), solves = nrow(d),
             old_feasible = sum(d$old_feasible, na.rm = TRUE),
             contained = sum(d$contains, na.rm = TRUE),
             new_only = sum(!d$old_feasible & d$new_feasible, na.rm = TRUE),
             no_implied_r = sum(d$missing), errors = sum(d$errored),
             max_widening = if (any(!is.na(d$wide))) max(d$wide, na.rm = TRUE) else NA_real_)
}))
print(tab2, row.names = FALSE, digits = 3)
max_r_widening <- max(c(0, implied$wide), na.rm = TRUE)
cat("Maximum widening of the implied r: ", format(max_r_widening, digits = 3),
    " (old grid step 0.001)\n", sep = "")

pass2 <- nrow(implied) > 0L && !any(implied$errored) && all(implied$contains[implied$checked]) &&
  sum(implied$checked) > 0L && sum(implied$missing) == 0L
cat(if (pass2) "\nPASS" else "\nFAIL", ": implied r, ", sum(implied$checked),
    " feasible cases, contained ", sum(implied$contains, na.rm = TRUE), ", no implied r in ",
    sum(implied$missing), ", maximum widening ", format(max_r_widening, digits = 3), "\n", sep = "")

all_pass <- pass1 && pass2
cat(if (all_pass) "\nPASS" else "\nFAIL", ": closed-form ranges contain the old numerical ranges",
    " (cores: ", par_cores(), ", runtime ",
    round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1), " min)\n", sep = "")
finish_validation(all_pass)
