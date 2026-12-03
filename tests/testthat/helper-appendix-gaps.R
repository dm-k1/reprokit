# What the appendix prints but check_reported() cannot check, shared by the gaps test and the
# round-trip test (ADR 0039 point 7, ADR 0040).
#
# check_reported() takes the matrix inputs (per-variable moments, the correlation matrix) for
# regression, moderation and mediation; what is left below is what no relation uses. The list
# only shrinks: a quantity is never hidden to make it shorter.

expected_gaps <- list(
  # Descriptives of the variables are not part of the correlation's relations.
  cor_pearson = c("m", "sd"),
  # Regression moments: the correlation matrix (r_all) and the X-by-Z moments (xz) are inputs
  # the appendix prints, but no relation takes them as a whole; the indirect effect's CI is
  # not derived from the descriptives.
  lm_multiple = "r_all",
  lm_moderation = c("r_all", "xz"),
  mediation_simple = c("indirect_ci_lower", "indirect_ci_upper", "r_all")
)

printed_but_unchecked <- function(name) {
  h <- reprokit:::get_handler(name)
  printed <- unique(c(h$apa, names(h$additions), names(h$extras)))
  setdiff(printed, reprokit:::relation_quantities(h))
}
