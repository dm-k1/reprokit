# Appendix round trip (ADR 0040): appendix() runs check_reported() on the numbers exactly as it
# prints them, for every test type, on its practice dataset and on N simulated datasets, at the
# default digits (2, 4) and at the lowest digits it allows (1, 1), with every optional extra.
# PASS criterion, over all cases:
#   0 round-trip aborts (reprokit_error_roundtrip),
#   0 numbers with status inconsistent or not reproducible,
#   and the not-checkable set equals the declared set in every case (the handler's declared
#   not-checkable quantities, the ADR 0039 gaps in tests/testthat/helper-appendix-gaps.R and the
#   mediation R squared and F, whose degrees of freedom are not printed).
# The table shows, per test type, the cases run, the aborts, the failing numbers, the set
# mismatches and the number of numbers verified, coherent and not checkable.
# REPROKIT_TEST_TYPES (comma-separated test names) restricts the run; REPROKIT_ROUNDTRIP_N sets
# the number of simulated datasets per test type (default 6).
# Run: Rscript inst/validation/check-appendix-roundtrip.R   (after devtools::load_all())

source("inst/validation/record.R")
source("tests/testthat/helper-appendix-gaps.R")  # expected_gaps
record_start("check-appendix-roundtrip", seed = 20261201)
set.seed(20261201)

n_sim <- suppressWarnings(as.integer(Sys.getenv("REPROKIT_ROUNDTRIP_N", "6")))
if (is.na(n_sim) || n_sim < 1L) n_sim <- 6L
unconfirmed_extras <- list(mediation_simple = c("r2", "f"))
digits_grid <- list(c(2L, 4L), c(1L, 1L))

practice <- function(file) {
  utils::read.csv(file.path("inst", "app", "practice", "data", file))
}

# Random data of a given size: a three-level factor, a two-level factor, correlated numbers,
# and a mediation structure with random path sizes.
simulate_data <- function() {
  n <- sample(c(60L, 120L, 180L), 1L)
  g <- factor(rep(c("a", "b", "c"), length.out = n))
  h <- factor(rep(c("u", "v"), each = n / 2))
  x <- rnorm(n)
  z <- rnorm(n)
  m <- runif(1, 0.1, 0.8) * x + rnorm(n)
  y <- runif(1, 0.1, 0.8) * m + runif(1, 0, 0.5) * x + 0.3 * z +
    (g == "b") * runif(1, 0, 0.6) + rnorm(n, sd = runif(1, 0.5, 3))
  data.frame(g = g, h = h, x = x, z = z, m = m, y = y, y2 = y + rnorm(n, sd = 0.5),
             cnt = factor(sample(c("p", "q", "r"), n, TRUE)),
             yes = factor(sample(c("no", "yes"), n, TRUE)),
             two = factor(rep(c("a", "b"), length.out = n)))
}

cases <- list(
  t_independent = list(
    practice = function() sufficient_stats(comprehension ~ medium,
                                           data = practice("reading-medium.csv"), test = "welch"),
    simulated = function(d) sufficient_stats(y ~ two, data = d, test = "student")),
  t_paired = list(
    practice = function() sufficient_stats(
      Pair(face_memory_before, face_memory_after) ~ 1,
      data = practice("face-memory-training.csv"), test = "paired"),
    simulated = function(d) sufficient_stats(Pair(y, y2) ~ 1, data = d, test = "paired")),
  t_one_sample = list(
    practice = function() sufficient_stats(loneliness ~ 1,
                                           data = practice("first-year-loneliness.csv"),
                                           test = "one_sample", mu = 4),
    simulated = function(d) sufficient_stats(y ~ 1, data = d, test = "one_sample", mu = 0.1)),
  anova_oneway = list(
    practice = function() sufficient_stats(anxiety_after ~ programme,
                                           data = practice("school-anxiety-programmes.csv"),
                                           test = "oneway"),
    simulated = function(d) sufficient_stats(y ~ g, data = d, test = "oneway")),
  anova_factorial = list(
    practice = function() sufficient_stats(lapses ~ shift * caffeine,
                                           data = practice("night-shift-attention.csv"),
                                           test = "factorial"),
    simulated = function(d) sufficient_stats(y ~ g * h, data = d, test = "factorial")),
  cor_pearson = list(
    practice = function() sufficient_stats(~ sleep_hours + stress,
                                           data = practice("sleep-stress.csv"), test = "pearson"),
    simulated = function(d) sufficient_stats(~ x + y, data = d, test = "pearson")),
  lm_simple = list(
    practice = function() sufficient_stats(stats::lm(
      sight_reading ~ practice_hours, data = practice("practice-sight-reading.csv"))),
    simulated = function(d) sufficient_stats(stats::lm(y ~ x, data = d))),
  lm_multiple = list(
    practice = function() sufficient_stats(stats::lm(
      burnout ~ workload + autonomy + support, data = practice("job-demands-burnout.csv"))),
    simulated = function(d) sufficient_stats(stats::lm(y ~ x + z + g, data = d))),
  lm_moderation = list(
    practice = function() sufficient_stats(stats::lm(
      wellbeing ~ stress * social_support, data = practice("stress-support-wellbeing.csv"))),
    simulated = function(d) sufficient_stats(stats::lm(y ~ x * z, data = d))),
  mediation_simple = list(
    practice = function() sufficient_stats(
      anxiety ~ mindfulness, data = practice("mindfulness-rumination-anxiety.csv"),
      test = "mediation", mediator = "rumination"),
    simulated = function(d) sufficient_stats(y ~ x, data = d, test = "mediation",
                                             mediator = "m")),
  chisq_independence = list(
    practice = function() sufficient_stats(~ reminder + attendance,
                                           data = practice("reminder-attendance.csv"),
                                           test = "chisq"),
    simulated = function(d) sufficient_stats(~ cnt + yes, data = d, test = "chisq")),
  chisq_gof = list(
    practice = function() sufficient_stats(~ room, data = practice("study-rooms.csv"),
                                           test = "gof"),
    simulated = function(d) sufficient_stats(~ cnt, data = d, test = "gof"))
)

wanted <- trimws(strsplit(Sys.getenv("REPROKIT_TEST_TYPES", ""), ",")[[1L]])
wanted <- wanted[nzchar(wanted)]
if (length(wanted) > 0L) {
  stopifnot(all(wanted %in% names(cases)))
  cases <- cases[wanted]
}

declared_set <- function(name) {
  h <- reprokit:::get_handler(name)
  unique(c(names(h$not_checkable), expected_gaps[[name]], unconfirmed_extras[[name]]))
}

run_case <- function(name, build) {
  s <- build()
  out <- list(aborts = 0L, failing = 0L, mismatch = 0L, verified = 0L, coherent = 0L,
              not_checkable = 0L, built = identical(s$handler, name))
  for (digits in digits_grid) {
    res <- tryCatch(
      suppressWarnings(appendix(s, sharing_reason = "Validation.", digits = digits[1L],
                                digits_added = digits[2L],
                                extra = names(reprokit:::get_handler(name)$extras))),
      error = function(e) e)
    if (inherits(res, "reprokit_error_roundtrip")) {
      out$aborts <- out$aborts + 1L
      next
    }
    if (inherits(res, "error")) stop(conditionMessage(res))
    check <- attr(res, "check")
    out$failing <- out$failing + sum(check$status %in% c("inconsistent", "not reproducible"))
    out$verified <- out$verified + sum(check$status == "verified")
    out$coherent <- out$coherent + sum(check$status == "coherent")
    open <- check$status == "not checkable"
    out$not_checkable <- out$not_checkable + sum(open)
    got <- unique(reprokit:::quantity_base(check$quantity[open]))
    if (!setequal(got, declared_set(name))) out$mismatch <- out$mismatch + 1L
  }
  out
}

cat("Appendix round trip: practice dataset + ", n_sim, " simulated per test type, digits ",
    "(2, 4) and (1, 1)\n\n", sep = "")
rows <- list()
for (name in names(cases)) {
  results <- list(run_case(name, cases[[name]]$practice))
  for (i in seq_len(n_sim)) {
    # A random draw can leave a cell under the disclosure threshold (n < 5), for which no
    # appendix is written by design: draw again.
    for (attempt in 1:50) {
      d <- simulate_data()
      res <- tryCatch(run_case(name, function() cases[[name]]$simulated(d)),
                      error = function(e) e)
      if (!inherits(res, "error") || !grepl("summaries_insufficient", conditionMessage(res))) break
    }
    if (inherits(res, "error")) stop(conditionMessage(res))
    results[[length(results) + 1L]] <- res
  }
  total <- function(field) sum(vapply(results, `[[`, integer(1), field))
  rows[[name]] <- data.frame(
    test = name, cases = length(results) * length(digits_grid), aborts = total("aborts"),
    failing = total("failing"), set_mismatch = total("mismatch"),
    verified = total("verified"), coherent = total("coherent"),
    not_checkable = total("not_checkable"),
    wrong_handler = sum(!vapply(results, `[[`, logical(1), "built")))
}
table <- do.call(rbind, rows)
rownames(table) <- NULL
print(table)

pass <- all(table$aborts == 0L, table$failing == 0L, table$set_mismatch == 0L,
            table$wrong_handler == 0L)
cat("\n", if (pass) "PASS" else "FAIL",
    ": 0 aborts, 0 inconsistent or not reproducible numbers, not-checkable set equals the ",
    "declared set in every case\n", sep = "")
finish_validation(pass)
