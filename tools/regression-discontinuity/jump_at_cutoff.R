# Jump in a percentage at an age cutoff, with its 95% confidence interval.
#
# Fits one polynomial on each side of the cutoff with fit_side(), and
# subtracts the two heights at the cutoff.
# nolint start: object_usage_linter. fit_side() is in the sibling file.
jump_at_cutoff <- function(by_age, outcome, bandwidth, degree = 1,
                           cutoff = 40) {
  below <- fit_side(by_age, outcome, FALSE, bandwidth, degree, cutoff)
  above <- fit_side(by_age, outcome, TRUE, bandwidth, degree, cutoff)
  estimate <- above$coefficients[1] - below$coefficients[1]
  se <- sqrt(above$covariance[1, 1] + below$covariance[1, 1])
  margin <- stats::qnorm(0.975) * se
  c(estimate = estimate, lower = estimate - margin, upper = estimate + margin)
}
# nolint end
