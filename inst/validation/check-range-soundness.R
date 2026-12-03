# Range soundness of the regression-from-moments relations (check A, ADR 0039): for random
# designs, the range the package derives for every regression number from n, the means, the SDs and
# the correlations, each rounded as a paper prints them, must contain the number computed from the
# unrounded raw data. The "truth" is base R on the raw data (summary(lm()), no reprokit formulas);
# the ranges come from the package's own relations (lm_moment_relations() and
# mediation_moment_relations(), the ones check_reported() uses).
#   One predictor: exact ranges. Two predictors: exact (closed-form quadratic roots) for b, beta,
#   the intercept, R2, adjusted R2, F and the model p; a Neumann enclosure for the SEs (they are
#   not linear in the outcome correlations, so no exact range is claimed). Three or more: Neumann
#   enclosures, "not evaluable" (reported, never silently counted as a pass) when the box is
#   unusable (||R^-1|| ||DR|| >= 1, a correlation or SD interval reaching its limit, ...).
# Groups: predictors k = 1..5 at 2 and 3 decimals (n between 12 and 400), a moderation (X, Z, X:Z)
# and a simple mediation (the paths a, b, c, c').
# PASS criterion, over all designs and all numbers:
#   every evaluable range contains the true value (with 1e-9 scaled slack for floating point),
#   i.e. 0 violations, AND every group has at least 100 numbers that were evaluable.
# "evaluable" is the share of numbers with a finite range; "median width" is the median of
# (upper - lower) / max(1, |true|), for information only (a narrow range is better; soundness is
# the criterion).
# Run: Rscript inst/validation/check-range-soundness.R   (after devtools::load_all())

source("inst/validation/record.R")
record_start("check-range-soundness", seed = 20261203)
set.seed(20261203)
options(width = 120)

n_designs <- 150L
slack <- 1e-9

# Raw data with correlated predictors and an outcome that depends on some of them.
simulate_design <- function(k, n) {
  A <- matrix(stats::rnorm(k * k), k)
  mix <- if (stats::runif(1) < 0.5) 0.3 else 0.9 # weak or strong collinearity
  S <- diag(k) * (1 - mix) + mix * tcrossprod(A) / max(1, sum(diag(tcrossprod(A))) / k)
  X <- matrix(stats::rnorm(n * k), n) %*% chol(S)
  X <- sweep(X, 2L, stats::runif(k, 20, 80) * (stats::runif(k) < 0.5), "+")
  X <- sweep(X, 2L, stats::runif(k, 0.5, 15), "*")
  y <- drop(X %*% stats::rnorm(k, 0, 0.1)) + stats::rnorm(n, 0, stats::runif(1, 0.5, 8))
  d <- as.data.frame(X)
  names(d) <- paste0("x", seq_len(k))
  d$y <- y
  d
}

# The numbers summary(lm()) gives, named like the relations' outputs.
lm_truth <- function(d, xs, y, paths = NULL, model = NULL) {
  fit <- stats::lm(stats::reformulate(xs, y), d)
  s <- summary(fit)
  cf <- stats::coef(s)
  sdx <- vapply(d[xs], stats::sd, numeric(1))
  out <- c(stats::setNames(cf[xs, 1L], paste0("b:", xs)),
           stats::setNames(cf[xs, 2L], paste0("se:", xs)),
           stats::setNames(cf[xs, 1L] * sdx / stats::sd(d[[y]]), paste0("beta:", xs)),
           "b:(Intercept)" = cf[1L, 1L], "se:(Intercept)" = cf[1L, 2L],
           r2 = s$r.squared, adj_r2 = s$adj.r.squared, f = s$fstatistic[[1L]],
           p_model = stats::pf(s$fstatistic[[1L]], s$fstatistic[[2L]], s$fstatistic[[3L]],
                               lower.tail = FALSE))
  if (!is.null(paths)) {
    names(out) <- sub(paste0("^(b|se|beta):", xs[1L], "$"), paste0("\\1:", paths[1L]), names(out))
    if (length(xs) > 1L) {
      names(out) <- sub(paste0("^(b|se|beta):", xs[2L], "$"), paste0("\\1:", paths[2L]), names(out))
    }
    out <- out[!grepl("Intercept|^beta", names(out))]
    for (q in c("r2", "f", "p_model")) names(out)[names(out) == q] <- paste0(q, ":", model)
    out <- out[!names(out) %in% "adj_r2"]
  }
  out
}

# Intervals of the inputs of `vars` (in canonical order) rounded to `digits` decimals.
rounded_intervals <- function(d, vars, spec, digits) {
  n <- nrow(d)
  M <- stats::cor(d[vars])
  iv <- function(x, dg) reported_interval(round(x, dg), dg, "=")
  out <- list(n = reported_interval(n, NA, "="))
  for (v in vars) {
    out[[paste0("m:", v)]] <- iv(mean(d[[v]]), digits)
    out[[paste0("sd:", v)]] <- iv(stats::sd(d[[v]]), digits)
  }
  for (i in seq_along(vars)[-1L]) {
    for (j in seq_len(i - 1L)) out[[moment_pair(spec, vars[j], vars[i])]] <- iv(M[j, i], digits)
  }
  out
}

# For each relation: the range at the rounded inputs and the true value.
score_relations <- function(relations, intervals, truth) {
  do.call(rbind, lapply(relations, function(rel) {
    rg <- rel$range(intervals, NULL)
    tv <- truth[[rel$output]]
    ok <- all(is.finite(rg))
    data.frame(output = rel$output, evaluable = ok,
               violated = ok && (tv < rg[[1L]] - slack * max(1, abs(tv)) ||
                                   tv > rg[[2L]] + slack * max(1, abs(tv))),
               width = if (ok) (rg[[2L]] - rg[[1L]]) / max(1, abs(tv)) else NA_real_,
               stringsAsFactors = FALSE)
  }))
}

# Rounded inputs for a model whose outcome is called "(response)" in the relations.
as_response <- function(d, xs) {
  d$`(response)` <- d$y
  d$y <- NULL
  d[c(xs, "(response)")]
}

run_regression <- function(k, digits) {
  d <- simulate_design(k, sample(12:400, 1L))
  xs <- names(d)[seq_len(k)]
  spec <- moment_spec(xs, "(response)", simple = k == 1L)
  truth <- lm_truth(d, xs, "y")
  dd <- as_response(d, xs)
  score_relations(lm_moment_relations(spec, xs), rounded_intervals(dd, c(xs, "(response)"), spec, digits),
                  truth)
}

run_moderation <- function(digits) {
  d <- simulate_design(2L, sample(12:400, 1L))
  names(d)[1:2] <- c("x", "z")
  d$xz <- d$x * d$z
  xs <- c("x", "z", "xz")
  nm <- c("x", "z", "x:z")
  spec <- moment_spec(nm, "(response)")
  truth <- lm_truth(d, xs, "y")
  names(truth) <- sub("xz", "x:z", names(truth), fixed = TRUE)
  dd <- stats::setNames(as_response(d, xs), c(nm, "(response)"))
  score_relations(lm_moment_relations(spec, nm), rounded_intervals(dd, c(nm, "(response)"), spec, digits),
                  truth)
}

run_mediation <- function(digits) {
  n <- sample(12:400, 1L)
  x <- stats::rnorm(n, stats::runif(1, 0, 50), stats::runif(1, 0.5, 10))
  m <- 0.4 * (x - mean(x)) + stats::rnorm(n, stats::runif(1, 0, 20), stats::runif(1, 1, 8))
  y <- 0.3 * m + 0.2 * (x - mean(x)) + stats::rnorm(n, 5, stats::runif(1, 1, 8))
  d <- data.frame(x = x, m = m, y = y)
  v <- list(x = "x", m = "m", y = "y")
  spec <- moment_spec("x", "m", c("x", "m", "y"))
  intervals <- rounded_intervals(d, c("x", "m", "y"), spec, digits)
  truth <- c(lm_truth(d, "x", "m", "a", "a"), lm_truth(d, "x", "y", "c", "c"),
             lm_truth(d, c("x", "m"), "y", c("c_prime", "b"), "b"))
  score_relations(mediation_moment_relations(v), intervals, truth)
}

groups <- rbind(
  data.frame(group = paste0("k", rep(1:5, each = 2), "_", rep(c(2, 3), 5), "dec"),
             k = rep(1:5, each = 2), digits = rep(c(2L, 3L), 5), stringsAsFactors = FALSE),
  data.frame(group = c("moderation_2dec", "moderation_3dec", "mediation_2dec", "mediation_3dec"),
             k = c(3L, 3L, 2L, 2L), digits = c(2L, 3L, 2L, 3L), stringsAsFactors = FALSE))

rows <- lapply(seq_len(nrow(groups)), function(i) {
  g <- groups$group[i]
  scores <- do.call(rbind, lapply(seq_len(n_designs), function(j) {
    if (startsWith(g, "moderation")) run_moderation(groups$digits[i])
    else if (startsWith(g, "mediation")) run_mediation(groups$digits[i])
    else run_regression(groups$k[i], groups$digits[i])
  }))
  data.frame(group = g, numbers = nrow(scores), evaluable = sum(scores$evaluable),
             share_evaluable = round(mean(scores$evaluable), 3),
             violations = sum(scores$violated),
             median_width = signif(stats::median(scores$width, na.rm = TRUE), 3),
             stringsAsFactors = FALSE)
})
table_out <- do.call(rbind, rows)
table_out$result <- ifelse(table_out$violations == 0L & table_out$evaluable >= 100L, "PASS", "FAIL")
print(table_out, row.names = FALSE)
pass <- all(table_out$result == "PASS")
cat(if (pass) "\nPASS" else "\nFAIL", ": ", sum(table_out$violations), " range violations in ",
    sum(table_out$evaluable), " evaluable numbers (", sum(table_out$numbers - table_out$evaluable),
    " not evaluable, skipped as the engine skips them)\n", sep = "")

finish_validation(pass)
