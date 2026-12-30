# The two parts of the g-formula, estimated from the screening rounds.
#
# An abnormal result says more about a woman's tendency to develop tumors
# when she had fewer screens in the round before it, so the models let
# each result interact with the interval that came before it.
#
# Returns p_abnormal and p_death, in the form that gformula_risk() takes.
fit_rounds_models <- function(dat) {
  abnormal_1 <- stats::glm(
    abnormal_1 ~ abnormal_0 * annual_0 + fh + age,
    family = stats::binomial, data = dat
  )
  abnormal_2 <- stats::glm(
    abnormal_2 ~ abnormal_0 * annual_0 + abnormal_1 * annual_1 +
      annual_0:abnormal_1 + fh + age,
    family = stats::binomial, data = dat
  )
  death <- stats::glm(
    death ~ abnormal_0 + annual_0 * abnormal_1 + annual_1 * abnormal_2 +
      annual_2 + fh + age,
    family = stats::binomial, data = dat
  )
  p_abnormal <- function(k, history) {
    model <- if (k == 1) abnormal_1 else abnormal_2
    p <- stats::predict(model, newdata = history, type = "response")
    return(p)
  }
  p_death <- function(history) {
    p <- stats::predict(death, newdata = history, type = "response")
    return(p)
  }
  result <- list(p_abnormal = p_abnormal, p_death = p_death)
  return(result)
}
