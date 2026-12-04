# What the appendix prints but check_reported() cannot check, shared by the gaps test and the
# round-trip test (ADR 0039 point 7, ADR 0040).
#
# Two kinds, kept apart. A printed quantity no relation uses is either not checkable by nature,
# with a reason the handler declares (`not_checkable`, shown in the coverage table and in the
# appendix), or work still to do. The second list is empty: a quantity is never hidden to keep
# it short, and a new gap would go here until a relation takes it.
#
# The matrices (`r_all`, and `xz`, the product term's mean, SD and correlations) are not gaps:
# the relations take them element by element, and relation_quantities() counts one as used
# when all its elements are.

# Handlers with a printed quantity no relation takes and no declared reason: none.
work_to_do <- list()

# Printed quantities that are not checkable by nature, with the reason, from the registry.
# cor_pearson: r and n fix t, df, p and the CI, and none depends on the variables' means and
#   SDs. mediation_simple: the indirect effect's CI is a bootstrap interval, a function of
#   the cases, not of the summaries.
unchecked_by_nature <- function(name) reprokit:::get_handler(name)$not_checkable

printed_but_unchecked <- function(name) {
  h <- reprokit:::get_handler(name)
  printed <- unique(c(h$apa, names(h$additions), names(h$extras)))
  setdiff(printed, reprokit:::relation_quantities(h))
}
