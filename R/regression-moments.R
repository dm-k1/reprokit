# Regression from moments (ADR 0039): n, the mean and SD of every variable and their
# correlations determine a linear regression with an intercept exactly. This file holds
#  - the shared formulas (`lm_centred_fit()` is the one `lm_reproduce()` uses too),
#  - the relations of check_reported() that recompute every coefficient, SE, beta,
#    intercept, R squared, adjusted R squared, F and model p from the moments, and
#  - the ranges of those relations over the rounding boxes of the moments, derived
#    mathematically (no sampling, no optimiser): exact for one predictor, exact for the
#    coefficients, intercept and R squared of two, and an enclosing (sound, not tight)
#    range from a Neumann-series bound on the inverse correlation matrix otherwise.
# The relations take only descriptive inputs (n, m, sd, r), so the engine classifies them as
# check A by itself.

# Shared formulas ------------------------------------------------------------------

# The intercept-model fit from centred cross-products: `sxx` and `sxy` (predictors, and
# predictors with the outcome), `tss` the outcome's, `n` the number of cases, `sum_w` the sum
# of weights (n unweighted), `m` the predictors' means and `y_mean` the outcome's.
lm_centred_fit <- function(sxx, sxy, tss, n, sum_w, m, y_mean) {
  p <- length(m)
  if (p > 0L) {
    sxx_inv <- solve(sxx)
    slopes <- drop(sxx_inv %*% sxy)
    rss <- tss - sum(sxy * slopes)
  } else {
    slopes <- numeric()
    rss <- tss
  }
  rdf <- n - p - 1
  sigma2 <- rss / rdf
  var_intercept <- sigma2 * (1 / sum_w + if (p > 0L) drop(t(m) %*% sxx_inv %*% m) else 0)
  list(slopes = slopes, intercept = y_mean - sum(m * slopes),
       se = sqrt(c(var_intercept, if (p > 0L) sigma2 * diag(sxx_inv))),
       sigma2 = sigma2, rss = rss, mss = tss - rss, rdf = rdf)
}

# Every number of a regression from n, the means, the SDs and the correlation matrix `R`
# (predictors first, the outcome last). Unweighted.
moment_fit <- function(n, m, sd, corr) {
  k <- length(m) - 1L
  x <- seq_len(k)
  sscp <- (n - 1) * corr * tcrossprod(sd)
  fit <- lm_centred_fit(sscp[x, x, drop = FALSE], sscp[x, k + 1L], sscp[k + 1L, k + 1L],
                        n, n, unname(m[x]), unname(m[[k + 1L]]))
  r2 <- fit$mss / (fit$mss + fit$rss)
  f <- (r2 / k) / ((1 - r2) / fit$rdf)
  list(b = unname(fit$slopes), se = unname(fit$se[-1L]), b0 = fit$intercept,
       se0 = fit$se[[1L]],
       beta = unname(fit$slopes * sd[x] / sd[[k + 1L]]), r2 = r2,
       adj_r2 = 1 - (1 - r2) * (n - 1) / fit$rdf, f = f,
       p_model = stats::pf(f, k, fit$rdf, lower.tail = FALSE))
}

# Spec of a regression on moments: `x` the predictors, `y` the outcome, `canon` the order
# used to name correlation pairs (shared by the models of a mediation), `simple` for the
# simple regression, whose one correlation is the scalar `r`.
moment_spec <- function(x, y = "(response)", canon = c(x, y), simple = FALSE) {
  list(x = x, y = y, vars = c(x, y), canon = canon, simple = simple)
}

# "r:a|b", the pair in canonical order ("|" because a product term is named "a:b").
moment_pair <- function(spec, a, b) {
  at <- match(c(a, b), spec$canon)
  if (at[1L] > at[2L]) {
    swap <- a
    a <- b
    b <- swap
  }
  if (spec$simple) "r" else paste0("r:", a, "|", b)
}

moment_inputs <- function(spec) {
  v <- spec$vars
  pairs <- utils::combn(length(v), 2L, function(i) moment_pair(spec, v[i[1L]], v[i[2L]]))
  c("n", paste0("m:", v), paste0("sd:", v), pairs)
}

# n, m, sd and R from named values (numbers) of the inputs.
moment_unpack <- function(vals, spec) {
  v <- spec$vars
  corr <- diag(length(v))
  for (i in seq_along(v)[-1L]) {
    for (j in seq_len(i - 1L)) corr[i, j] <- corr[j, i] <- vals[[moment_pair(spec, v[j], v[i])]]
  }
  list(n = vals$n, m = vapply(v, function(q) vals[[paste0("m:", q)]], numeric(1)),
       sd = vapply(v, function(q) vals[[paste0("sd:", q)]], numeric(1)), corr = corr)
}

# The value of one output at point values; NaN when the correlation matrix is singular.
moment_value <- function(spec, kind, j, point) {
  fit <- tryCatch(moment_fit(point$n, point$m, point$sd, point$corr),
                  error = function(e) NULL)
  if (is.null(fit)) return(NaN)
  out <- fit[[kind]]
  if (!is.null(j)) out <- out[[j]]
  unname(out)
}

# Interval arithmetic (closed intervals c(lower, upper)) ----------------------------------

iv_mul <- function(x, y) {
  p <- c(x[1L] * y[1L], x[1L] * y[2L], x[2L] * y[1L], x[2L] * y[2L])
  c(min(p), max(p))
}
iv_sum <- function(parts) {
  c(sum(vapply(parts, `[`, numeric(1), 1L)), sum(vapply(parts, `[`, numeric(1), 2L)))
}
iv_clip <- function(x, lower, upper) c(max(lower, min(x[1L], upper)), min(upper, max(x[2L], lower)))
iv_union <- function(parts) {
  c(min(vapply(parts, `[`, numeric(1), 1L)), max(vapply(parts, `[`, numeric(1), 2L)))
}

# The box --------------------------------------------------------------------------------

# Bounds of every input as the exact integers n can be, vectors of lower and upper bounds of
# m and sd and matrices of those of the correlations. NULL when the box is not usable (an
# SD that can be zero or negative, a correlation of -1 or 1 in reach, no whole n above k + 1).
moment_box <- function(spec, intervals) {
  v <- spec$vars
  k <- length(spec$x)
  n <- interval_bounds(intervals$n)
  ns <- seq.int(ceiling(n$lower - 1e-9), floor(n$upper + 1e-9))
  if (length(ns) == 0L || length(ns) > 200L || min(ns) < k + 2) return(NULL)
  get <- function(q) interval_bounds(intervals[[q]])
  m <- lapply(paste0("m:", v), get)
  sd <- lapply(paste0("sd:", v), get)
  if (any(vapply(sd, function(b) !(b$lower > 0), logical(1)))) return(NULL)
  r_lo <- r_hi <- diag(length(v))
  for (i in seq_along(v)[-1L]) {
    for (j in seq_len(i - 1L)) {
      b <- get(moment_pair(spec, v[j], v[i]))
      if (!(b$lower > -1 && b$upper < 1)) return(NULL)
      r_lo[i, j] <- r_lo[j, i] <- b$lower
      r_hi[i, j] <- r_hi[j, i] <- b$upper
    }
  }
  pick <- function(parts, side) vapply(parts, function(b) b[[side]], numeric(1))
  list(n = ns, k = k, mlo = pick(m, "lower"), mhi = pick(m, "upper"),
       slo = pick(sd, "lower"), shi = pick(sd, "upper"), r_lo = r_lo, r_hi = r_hi)
}

# Exact range for one predictor: the output is, for fixed n, a multilinear function of the
# means, the SDs (through 1 / SD) and r, except for the squares of r and of the mean of X,
# whose stationary points r = 0 and m_x = 0 are added to the candidates; the extremes of a
# smooth function over a box are at corners or at interior stationary points of its faces.
# SE, R squared, F and the model p are functions of r^2 (stationary at 0), the intercept's SE
# is a product of positive factors in (1 - r^2), m_x^2, SD_x and SD_y, each handled so.
moment_range_one <- function(spec, kind, j, bx) {
  zero <- function(lo, hi) if (lo < 0 && hi > 0) 0
  axes <- list(mx = c(bx$mlo[1L], bx$mhi[1L], zero(bx$mlo[1L], bx$mhi[1L])),
               my = c(bx$mlo[2L], bx$mhi[2L]), sx = c(bx$slo[1L], bx$shi[1L]),
               sy = c(bx$slo[2L], bx$shi[2L]),
               r = c(bx$r_lo[1L, 2L], bx$r_hi[1L, 2L], zero(bx$r_lo[1L, 2L], bx$r_hi[1L, 2L])),
               n = bx$n)
  grid <- do.call(expand.grid, c(axes, list(KEEP.OUT.ATTRS = FALSE)))
  values <- vapply(seq_len(nrow(grid)), function(i) {
    g <- grid[i, ]
    moment_value(spec, kind, j, list(n = g$n, m = c(g$mx, g$my), sd = c(g$sx, g$sy),
                                     corr = matrix(c(1, g$r, g$r, 1), 2L)))
  }, numeric(1))
  range(values)
}

# Two predictors ---------------------------------------------------------------------------
# With a = r(X1, Y), c = r(X2, Y) and r = r(X1, X2):
#   beta1 = (a - r c) / (1 - r^2), beta2 = (c - r a) / (1 - r^2),
#   R2 = (a^2 + c^2 - 2 a c r) / (1 - r^2).
# For fixed r both betas are linear in (a, c) and so is any weighted sum w1 beta1 + w2 beta2,
# whose extremes in (a, c) are at corners. As a function of r, with U = w1 a + w2 c and
# P = w1 c + w2 a, (U - r P) / (1 - r^2) has the derivative numerator
# -P r^2 + 2 U r - P, so it is stationary at the roots of that quadratic (at r = 0 when P = 0).
# The coefficient b_j = SD_y / SD_j beta_j is a product of independent positive and free
# factors and the intercept my - SD_y sum_j (m_j / SD_j) beta_j is separable in my, SD_y and
# the sum: the extremes of each are at the extremes of the factors (checked against a dense
# grid in inst/validation/check-moment-ranges.R).
# R2 is stationary, for fixed other values: in r at r = a/c and r = c/a (the derivative's
# numerator is a c r^2 - (a^2 + c^2) r + a c); in a at a = r c (value c^2); in c at c = r a
# (value a^2); in (a, c) together and in all three at a = c = 0 (value 0). Every candidate
# below is a point of the box, so the range is exact; it is clipped to [0, 1], which every
# correlation matrix satisfies.
# NOT exact: the SEs. The r-derivative of the SE of b1 has the cubic numerator
# 2 r - 2 r^3 + 2 a c + 6 a c r^2 - 4 r (a^2 + c^2), so SE and the SE of the intercept are
# not linear in (a, c) and are enclosed with the general bound below, not given exactly.

# The extreme values of w1 beta1 + w2 beta2 over the box, for the corner weights `w`
# (a list of c(w1, w2)).
moment_two_sum <- function(w, bx) {
  ends <- function(lo, hi) unique(c(lo, hi))
  a <- ends(bx$r_lo[1L, 3L], bx$r_hi[1L, 3L])
  c2 <- ends(bx$r_lo[2L, 3L], bx$r_hi[2L, 3L])
  rl <- bx$r_lo[1L, 2L]
  ru <- bx$r_hi[1L, 2L]
  values <- unlist(lapply(w, function(wi) {
    unlist(lapply(a, function(av) {
      unlist(lapply(c2, function(cv) {
        u <- wi[1L] * av + wi[2L] * cv
        p <- wi[1L] * cv + wi[2L] * av
        roots <- if (abs(p) < 1e-14) {
          0
        } else if (u^2 >= p^2) {
          (u + c(-1, 1) * sqrt(u^2 - p^2)) / p
        }
        r <- c(rl, ru, 0, roots)
        r <- r[r >= rl & r <= ru]
        (u - r * p) / (1 - r^2)
      }))
    }))
  }))
  c(min(values), max(values))
}

moment_two_r2 <- function(bx) {
  al <- bx$r_lo[1L, 3L]
  au <- bx$r_hi[1L, 3L]
  cl <- bx$r_lo[2L, 3L]
  cu <- bx$r_hi[2L, 3L]
  rl <- bx$r_lo[1L, 2L]
  ru <- bx$r_hi[1L, 2L]
  f <- function(a, c, r) (a^2 + c^2 - 2 * a * c * r) / (1 - r^2)
  corners <- expand.grid(a = c(al, au), c = c(cl, cu), r = c(rl, ru))
  values <- f(corners$a, corners$c, corners$r)
  for (i in seq_len(nrow(corners))) {
    a <- corners$a[i]
    c <- corners$c[i]
    if (a != 0 && c != 0) {
      r <- c(a / c, c / a)
      r <- r[r >= rl & r <= ru]
      if (length(r) > 0L) values <- c(values, f(a, c, r))
    }
  }
  # a = r c for some r in the box, c at an end of its box: R2 = c^2
  reach <- function(end, lo, hi, other_lo, other_hi) {
    products <- c(rl * end, ru * end)
    min(products) <= other_hi && max(products) >= other_lo
  }
  for (c in c(cl, cu)) if (reach(c, rl, ru, al, au)) values <- c(values, c^2)
  for (a in c(al, au)) if (reach(a, rl, ru, cl, cu)) values <- c(values, a^2)
  if (al <= 0 && au >= 0 && cl <= 0 && cu >= 0) values <- c(values, 0)
  iv_clip(c(min(values), max(values)), 0, 1)
}

# Enclosure for three or more predictors (and the SEs of two) ----------------------------
# The correlation matrix R of the predictors lies in a box: R = Rm + D with the midpoint Rm
# and |D_ij| <= E_ij (the half-widths; the diagonal is 1). If rho = ||Rm^-1|| ||D|| < 1 in the
# infinity norm, the Neumann series gives
#   ||R^-1 - Rm^-1|| <= ||Rm^-1||^2 ||D|| / (1 - rho),
# which bounds every entry of R^-1 - Rm^-1 (an entry is at most the norm), and every R in the
# box is invertible. A box whose midpoint is positive definite and in which no R is singular
# holds only positive definite matrices (the eigenvalues are continuous and never cross 0).
# Everything else is interval arithmetic on beta = R^-1 r_y, R2 = r_y' beta (clipped to
# [0, 1)), SEs and the intercept: sound, not tight. When rho >= 1, or Rm is not positive
# definite, the range is not evaluable (NaN).
moment_enclosure_parts <- function(bx) {
  k <- bx$k
  x <- seq_len(k)
  r_mid <- (bx$r_lo[x, x, drop = FALSE] + bx$r_hi[x, x, drop = FALSE]) / 2
  half <- (bx$r_hi[x, x, drop = FALSE] - bx$r_lo[x, x, drop = FALSE]) / 2
  if (is.null(tryCatch(chol(r_mid), error = function(e) NULL))) return(NULL)
  inverse <- solve(r_mid)
  size <- norm(inverse, "I")
  d <- max(rowSums(half))
  rho <- size * d
  if (!is.finite(rho) || rho >= 1) return(NULL)
  delta <- size^2 * d / (1 - rho)
  lo <- inverse - delta
  hi <- inverse + delta
  diag(lo) <- pmax(diag(lo), 0)
  entry <- function(i, j) c(lo[i, j], hi[i, j])
  ry <- lapply(x, function(i) c(bx$r_lo[i, k + 1L], bx$r_hi[i, k + 1L]))
  beta <- lapply(x, function(i) iv_sum(lapply(x, function(j) iv_mul(entry(i, j), ry[[j]]))))
  r2 <- iv_clip(iv_sum(lapply(x, function(i) iv_mul(ry[[i]], beta[[i]]))), 0, 1)
  list(entry = entry, beta = beta, r2 = r2)
}

# The interval of w_i = m_i / SD_i over the box.
moment_w <- function(bx, i) {
  p <- c(bx$mlo[i] / bx$slo[i], bx$mlo[i] / bx$shi[i], bx$mhi[i] / bx$slo[i], bx$mhi[i] / bx$shi[i])
  c(min(p), max(p))
}

# The pieces of the two-predictor case that are exact: R squared, the standardised
# coefficients and the interval of sum_j w_j beta_j (for the intercept).
moment_two_parts <- function(bx) {
  w1 <- unique(moment_w(bx, 1L))
  w2 <- unique(moment_w(bx, 2L))
  corners <- unlist(lapply(w1, function(a) lapply(w2, function(b) c(a, b))), recursive = FALSE)
  list(r2 = moment_two_r2(bx),
       beta = list(moment_two_sum(list(c(1, 0)), bx), moment_two_sum(list(c(0, 1)), bx)),
       sum = moment_two_sum(corners, bx))
}

# The enclosure's pieces plus the interval of sum_j w_j beta_j.
moment_enclosure <- function(bx) {
  parts <- moment_enclosure_parts(bx)
  if (is.null(parts)) return(NULL)
  parts$sum <- iv_sum(lapply(seq_len(bx$k), function(i) iv_mul(moment_w(bx, i), parts$beta[[i]])))
  parts
}

# Assemble one output from the parts for each whole n; the union over n is the range.
# `parts` has r2, beta (per predictor), sum (the interval of sum_j w_j beta_j) and, for the
# SEs only, entry(i, j), the interval of an entry of R^-1.
moment_assemble <- function(kind, j, bx, parts) {
  k <- bx$k
  y <- k + 1L
  sy <- c(bx$slo[y], bx$shi[y])
  scale <- function(i) iv_mul(sy, c(1 / bx$shi[i], 1 / bx$slo[i]))
  one_n <- function(n) {
    rdf <- n - k - 1
    r2 <- parts$r2
    f <- (r2 / k) / ((1 - r2) / rdf)
    switch(
      kind, # nolint: indentation_linter
      b = iv_mul(scale(j), parts$beta[[j]]),
      beta = parts$beta[[j]],
      b0 = {
        s <- iv_mul(sy, parts$sum)
        c(bx$mlo[y] - s[2L], bx$mhi[y] - s[1L])
      },
      r2 = r2,
      adj_r2 = 1 - (1 - r2) * (n - 1) / rdf,
      f = f,
      p_model = rev(stats::pf(f, k, rdf, lower.tail = FALSE)),
      se = {
        resid <- iv_mul(c(1 - r2[2L], 1 - r2[1L]), parts$entry(j, j))
        iv_mul(scale(j), sqrt(pmax(resid, 0) / rdf))
      },
      se0 = {
        q <- iv_sum(lapply(seq_len(k), function(i) {
          iv_sum(lapply(seq_len(k), function(l) {
            iv_mul(iv_mul(moment_w(bx, i), moment_w(bx, l)), parts$entry(i, l))
          }))
        }))
        lead <- (n - 1) / n + c(max(q[1L], 0), max(q[2L], 0))
        var <- iv_mul(iv_mul(c(1 - r2[2L], 1 - r2[1L]), sy^2), lead)
        sqrt(pmax(var, 0) / rdf)
      })
  }
  iv_union(lapply(bx$n, one_n))
}

# The range of one output over the box: c(lower, upper), or c(NaN, NaN) when not evaluable.
moment_range <- function(spec, kind, j, intervals) {
  none <- c(lower = NaN, upper = NaN)
  bx <- moment_box(spec, intervals)
  if (is.null(bx)) return(none)
  out <- if (bx$k == 1L) {
    moment_range_one(spec, kind, j, bx)
  } else {
    exact <- bx$k == 2L && !kind %in% c("se", "se0")
    parts <- if (exact) moment_two_parts(bx) else moment_enclosure(bx)
    if (is.null(parts)) return(none)
    moment_assemble(kind, j, bx, parts)
  }
  if (!all(is.finite(out))) return(none)
  c(lower = out[[1L]], upper = out[[2L]])
}

# Relations ---------------------------------------------------------------------------------

# One relation per output. `outputs` is a data frame of kind, j (the predictor index or NA),
# name (the quantity) and falsifies. The relation's fn evaluates the shared formulas at a point
# (used by the engine to derive and to check at point values); its range is derived above.
moment_relations <- function(spec, outputs) {
  inputs <- moment_inputs(spec)
  lapply(seq_len(nrow(outputs)), function(i) {
    kind <- outputs$kind[i]
    j <- if (is.na(outputs$j[i])) NULL else outputs$j[i]
    relation(
      paste0(kind, "_from_moments:", outputs$name[i]), # nolint: indentation_linter
      inputs,
      outputs$name[i],
      function(vals, variant) moment_value(spec, kind, j, moment_unpack(vals, spec)),
      falsifies = outputs$falsifies[i],
      range = function(intervals, variant) moment_range(spec, kind, j, intervals))
  })
}

moment_outputs <- function(kinds, js, names, falsifies = TRUE) {
  data.frame(kind = kinds, j = js, name = names, falsifies = falsifies,
             stringsAsFactors = FALSE)
}

# The outputs of a regression: per predictor b, SE and beta (beta never falsifies: papers
# write beta for the unstandardised b and the other way round), the intercept's b and SE, and
# the model's R squared, adjusted R squared, F and p.
moment_outputs_lm <- function(spec) {
  k <- length(spec$x)
  model <- c("r2", "adj_r2", "f", "p_model")
  rbind(
    moment_outputs("b", seq_len(k), paste0("b:", spec$x)), # nolint: indentation_linter
    moment_outputs("se", seq_len(k), paste0("se:", spec$x)),
    moment_outputs("beta", seq_len(k), paste0("beta:", spec$x), FALSE),
    moment_outputs(c("b0", "se0"), NA_integer_, c("b:(Intercept)", "se:(Intercept)")),
    moment_outputs(model, NA_integer_, model))
}

# The outputs of one of a mediation's regressions: b and SE of the coefficients, named by
# the path each is (`paths`, one per predictor), and the model's R squared, F and p, named by
# the path of the model ("r2:a").
moment_outputs_path <- function(spec, paths, model) {
  k <- length(spec$x)
  fit <- c("r2", "f", "p_model")
  rbind(
    moment_outputs("b", seq_len(k), paste0("b:", paths)), # nolint: indentation_linter
    moment_outputs("se", seq_len(k), paste0("se:", paths)),
    moment_outputs(fit, NA_integer_, paste0(fit, ":", model)))
}

# The moment relations of a regression handler, for the model `spec`. The coefficients
# reported must be among the model's variables (the variables given are taken to be the
# model's predictors: a moment relation says nothing about a model with others), and the
# number of predictors must agree with `k` when it is known.
lm_moment_relations <- function(spec, terms, k = NULL) {
  if (is.null(spec)) return(list())
  extra <- setdiff(terms, c(spec$x, "(Intercept)"))
  if (length(extra) > 0L) {
    abort_input(
      "The coefficient", if (length(extra) > 1L) "s ", " ",
      paste0("'", extra, "'", collapse = ", "), " ",
      if (length(extra) > 1L) "are" else "is",
      " not among the variables whose moments are given (",
      paste0("'", spec$x, "'", collapse = ", "), ")."
    )
  }
  if (!is.null(k) && k != length(spec$x)) {
    abort_input(
      "`k` (or df1) says ", k, " predictors, but the moments are given for ",
      length(spec$x), " (", paste0("'", spec$x, "'", collapse = ", "), ")."
    )
  }
  moment_relations(spec, moment_outputs_lm(spec))
}

# The moment relations of a simple mediation with the variables `v` (list(x, m, y), names):
# its three regressions, a (M on X), c (Y on X) and the one holding b and c' (Y on X and M),
# all with the correlations named in the order X, M, Y.
mediation_moment_relations <- function(v) {
  if (is.null(v)) return(list())
  canon <- c(v$x, v$m, v$y)
  model <- function(x, y, paths, name) {
    spec <- moment_spec(x, y, canon)
    moment_relations(spec, moment_outputs_path(spec, paths, name))
  }
  c(model(v$x, v$m, "a", "a"),
    model(v$x, v$y, "c", "c"),
    model(c(v$x, v$m), v$y, c("c_prime", "b"), "b"))
}

# Wiring ------------------------------------------------------------------------------------

# The coefficients a regression handler builds relations for: the ones given, else the
# predictors of the variables given, else a placeholder "x".
moment_terms <- function(terms, variables) {
  if (!is.null(terms)) return(terms)
  if (!is.null(variables$x)) variables$x else "x"
}

# `variables` is a list of names: `x` the predictors of a regression (the product term of a
# moderation among them), or `x`, `m`, `y` for a mediation.
check_moment_variables <- function(value) {
  ok <- is.list(value) && length(value) > 0L && !is.null(names(value)) &&
    all(names(value) %in% c("x", "m", "y")) &&
    all(vapply(value, function(v) {
      is.character(v) && length(v) >= 1L && !anyNA(v) && all(nzchar(v))
    }, logical(1)))
  if (!ok || anyDuplicated(unlist(value))) {
    abort_input("`variables` must be a list of distinct variable names (`x`, and for a ",
                "mediation `m` and `y`).")
  }
  invisible(value)
}

lm_moment_spec <- function(variables, simple) {
  if (is.null(variables)) return(NULL)
  if (is.null(variables$x)) abort_input("`variables` needs the predictors, `x`.")
  if (simple && length(variables$x) != 1L) {
    abort_input("Simple regression has one predictor; moments were given for ",
                paste0("'", variables$x, "'", collapse = ", "), ".")
  }
  moment_spec(variables$x, "(response)", simple = simple)
}
