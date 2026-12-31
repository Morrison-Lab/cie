# Weighted polynomial through the percentages on one side of an age cutoff.
#
# `by_age` has one row per year of age. `outcome` names the column of
# percentages, and the column with "_se" added has their standard errors.
# Uses the `bandwidth` years of age next to the cutoff on one side, and leaves
# out the year of age that starts at the cutoff. Each year of age counts at its
# middle, so age 39 sits half a year below a cutoff of 40.
#
# Returns the coefficients, with the height at the cutoff first, and their
# covariance matrix.
fit_side <- function(by_age, outcome, above, bandwidth, degree = 1,
                     cutoff = 40) {
  direction <- if (above) 1 else -1
  ages <- cutoff + direction * seq_len(bandwidth)
  stopifnot(all(ages %in% by_age$age), bandwidth > degree)
  used <- by_age[match(ages, by_age$age), ]
  powers <- outer(used$age + 0.5 - cutoff, 0:degree, `^`)
  weight <- 1 / used[[paste0(outcome, "_se")]]^2
  covariance <- solve(crossprod(powers, weight * powers))
  coefficients <- covariance %*% crossprod(powers, weight * used[[outcome]])
  list(coefficients = as.vector(coefficients), covariance = covariance)
}
