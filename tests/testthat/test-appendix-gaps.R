# What the appendix prints but check_reported() cannot check (ADR 0039, point 7).
#
# The appendix prints a test's APA numbers (block A), its additions (block B) and its
# extras. A printed quantity is checkable when some relation uses it. The ones no relation
# uses are listed below per handler. The list is the work still to do: when a quantity
# gains a relation, this test fails until it is removed here, so the list only shrinks.
# It can be emptied only by adding relations (the regression and mediation moments need a
# matrix input first), never by hiding quantities.

test_that("the quantities the appendix prints but nothing checks are the expected ones", {
  for (name in reprokit::handlers()) {
    # A handler without a design (the family dispatcher) prints no appendix of its own.
    if (is.null(reprokit:::get_handler(name)$design)) next
    expected <- if (is.null(expected_gaps[[name]])) character() else expected_gaps[[name]]
    expect_setequal(printed_but_unchecked(name), expected)
  }
})
