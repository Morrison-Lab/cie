# Risk of a measured binary outcome, from the risk of the true outcome and the
# sensitivity and specificity of the measurement.
measured_risk <- function(risk, sensitivity, specificity) {
  stopifnot(
    risk >= 0, risk <= 1,
    sensitivity >= 0, sensitivity <= 1,
    specificity >= 0, specificity <= 1
  )
  result <- (1 - specificity) + (sensitivity + specificity - 1) * risk
  return(result)
}
