# Mean outcome if everyone followed each strategy, by the parametric g-formula.
#
# `dat` holds one row per person, with the strategy in `annual`
# (1 annual, 0 biennial) and the outcome on the left side of `outcome_formula`.
gformula_risks <- function(dat, outcome_formula) {
  # Fit: how does the outcome depend on the strategy and the covariates?
  fit <- stats::glm(outcome_formula, family = stats::binomial, data = dat)
  # Predict for every person, first as a biennial and then as an annual
  # screener, and average the predictions over the whole cohort.
  risk_under <- function(strategy) {
    dat$annual <- strategy
    mean(stats::predict(fit, dat, type = "response"))
  }
  c(biennial = risk_under(0), annual = risk_under(1))
}
