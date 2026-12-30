# Both estimates of the risk difference that need no outcome of a woman who
# left: from the complete cases, and from the same women weighted for
# selection by a model for staying with the strategy-by-history interaction.
# nolint start: object_usage_linter.
estimates_from_stayers <- function(dat) {
  estimates <- c(
    "Complete cases" = risk_difference(dat[dat$stayed == 1, ]),
    "Weighted" = weighted_risk_difference(
      dat, retention_formula = stayed ~ annual * fh
    )
  )
  return(estimates)
}
# nolint end
