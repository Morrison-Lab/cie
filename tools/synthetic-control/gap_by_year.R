# Outcome of one place minus its synthetic control, in every year.
#
# The arguments are those of synthetic_weights().
gap_by_year <- function(outcomes, place, last) {
  # nolint start: object_usage_linter.
  weights <- synthetic_weights(outcomes, place, last)
  # nolint end
  outcomes[place, ] - drop(weights %*% outcomes[names(weights), , drop = FALSE])
}
