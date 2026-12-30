# The risk difference that a complete-case analysis approaches as the trial
# grows: each group's true risk, averaged over the women expected to stay.
#
# `risks` is the output of `risk_by_history()`.
# nolint start: object_usage_linter.
expected_complete_case_rd <- function(risks) {
  kept_annual <- risks$women * retention_probability(annual = 1, fh = risks$fh)
  kept_biennial <- risks$women *
    retention_probability(annual = 0, fh = risks$fh)
  difference <- stats::weighted.mean(risks$annual, w = kept_annual) -
    stats::weighted.mean(risks$biennial, w = kept_biennial)
  return(difference)
}
# nolint end
