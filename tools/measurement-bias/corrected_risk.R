# Risk of a true binary outcome, from the risk of the measured outcome and the
# sensitivity and specificity of the measurement: the inverse of
# measured_risk(). A result outside 0 to 1 is returned as it is, because it
# shows that the measured risk and the two parameters cannot all be right.
corrected_risk <- function(measured, sensitivity, specificity) {
  stopifnot(
    measured >= 0, measured <= 1,
    sensitivity + specificity > 1
  )
  result <- (measured + specificity - 1) / (sensitivity + specificity - 1)
  return(result)
}
