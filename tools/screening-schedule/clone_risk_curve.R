# The risk of death by each month among clones who are still followed.
#
# clones: rows of clone_for_schedule(), in which each row counts `weight`
#   times. The risk is one minus the product of the monthly chances of
#   surviving, so a censored clone counts until the month in which she is
#   censored.
clone_risk_curve <- function(clones, weight = rep(1, nrow(clones))) {
  stay <- clones$censored == 0
  month <- clones$month[stay]
  deaths <- rowsum(weight[stay] * clones$died[stay], month)
  at_risk <- rowsum(weight[stay], month)
  risk <- 1 - cumprod(1 - as.vector(deaths / at_risk))
  result <- data.frame(month = as.integer(rownames(at_risk)), risk = risk)
  return(result)
}
