# IP weighted mean outcome under each strategy (the Hajek estimator), with
# weights from a logistic model for the strategy.
#
# `dat` holds one row per person, with the strategy in `annual`
# (1 annual, 0 biennial) and the outcome in `died` (1 or 0).
ipw_risks <- function(dat, propensity_formula) {
  fit <- stats::glm(propensity_formula, family = stats::binomial, data = dat)
  p_annual <- stats::fitted(fit)
  risk_under <- function(strategy, p_strategy) {
    followed <- dat$annual == strategy
    stats::weighted.mean(dat$died[followed], 1 / p_strategy[followed])
  }
  c(
    biennial = risk_under(0, 1 - p_annual),
    annual = risk_under(1, p_annual)
  )
}
