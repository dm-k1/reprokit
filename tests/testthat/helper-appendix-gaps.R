# What the appendix prints but check_reported() cannot check, shared by the gaps test and the
# round-trip test (ADR 0039 point 7, ADR 0040).
#
# ADR 0039 part 2 gives check_reported() the matrix inputs these need (per-variable moments,
# the correlation matrix); the gaps below then shrink, and both tests fail until the list is
# updated. It only shrinks: a quantity is never hidden to make it shorter.

expected_gaps <- list(
  # Descriptives of the variables are not part of the correlation's relations.
  cor_pearson = c("m", "sd"),
  # Regression moments: per-variable means and SDs, the correlation matrix (r_all) and the
  # X-by-Z moments (xz) are inputs the appendix prints, but no relation takes them yet.
  lm_simple = "m",
  lm_multiple = c("n", "m", "r_all"),
  lm_moderation = c("n", "m", "r_all", "xz"),
  mediation_simple = c("m", "sd", "indirect_ci_lower", "indirect_ci_upper", "r_all")
)

printed_but_unchecked <- function(name) {
  h <- reprokit:::get_handler(name)
  printed <- unique(c(h$apa, names(h$additions), names(h$extras)))
  setdiff(printed, reprokit:::relation_quantities(h))
}
