# Augmented IP weighted mean outcome under each strategy.
#
# `dat` holds one row per person, with the strategy in `annual`
# (1 annual, 0 biennial) and the outcome in `died` (1 or 0), which is also the
# left side of `outcome_formula`.
aipw_risks <- function(dat, outcome_formula, propensity_formula) {
  outcome_fit <- stats::glm(outcome_formula,
                            family = stats::binomial, data = dat)
  propensity_fit <- stats::glm(propensity_formula,
                               family = stats::binomial, data = dat)
  p_annual <- stats::fitted(propensity_fit)
  risk_under <- function(strategy, p_strategy) {
    followed <- dat$annual == strategy
    everyone <- dat
    everyone$annual <- strategy
    predicted <- stats::predict(outcome_fit, everyone, type = "response")
    # Start from the prediction, then add the weighted prediction error of the
    # people who followed the strategy. Nobody else's error is observed.
    mean(predicted + followed / p_strategy * (dat$died - predicted))
  }
  c(
    biennial = risk_under(0, 1 - p_annual),
    annual = risk_under(1, p_annual)
  )
}
