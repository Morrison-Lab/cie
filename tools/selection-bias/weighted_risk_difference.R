# Risk difference among the women who stay (`stayed` is 1), each counted as one
# over her estimated probability of staying.
#
# `retention_formula` is the logistic model for staying. It is fitted to
# everybody in `dat`, because staying is known for the women who left too.
# nolint start: object_usage_linter.
weighted_risk_difference <- function(dat, retention_formula) {
  retention_model <- stats::glm(
    retention_formula, family = stats::binomial, data = dat
  )
  kept <- dat$stayed == 1
  weight <- 1 / stats::fitted(retention_model)[kept]
  estimate <- risk_difference(dat[kept, ], weight = weight)
  return(estimate)
}
# nolint end
