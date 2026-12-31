# Estimated effect in one year from a fit of fit_segments(), with its 95%
# confidence interval: the second line minus the first line in that year.
effect_in_year <- function(fit, year) {
  start <- attr(fit, "start")
  stopifnot(year >= start)
  contrast <- c(0, 0, 1, year - start)
  estimate <- sum(contrast * stats::coef(fit))
  variance <- drop(contrast %*% stats::vcov(fit) %*% contrast)
  margin <- stats::qt(0.975, stats::df.residual(fit)) * sqrt(variance)
  c(estimate = estimate, lower = estimate - margin, upper = estimate + margin)
}
