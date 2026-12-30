# The g-formula for a strategy over three rounds with a yes-or-no result.
#
# Averages the risk of death over every sequence of results that a woman
# could have after round 0, each weighted by its probability under the
# strategy.
#
# dat: one row per woman, with `abnormal_0` and the baseline covariates.
# strategy: function(k, abnormal) that returns 1 (annual) or 0 (biennial).
# p_abnormal: function(k, history) for the probability of an abnormal
#   result at the start of round k, given the columns of `history`.
# p_death: function(history) for the probability of death by the end.
#
# Returns the mean risk over the rows of `dat`.
gformula_risk <- function(dat, strategy, p_abnormal, p_death) {
  risk <- rep(0, nrow(dat))
  for (result_1 in 0:1) {
    for (result_2 in 0:1) {
      history <- dat
      history$annual_0 <- strategy(0, dat$abnormal_0)
      p_1 <- p_abnormal(1, history)
      history$abnormal_1 <- result_1
      history$annual_1 <- strategy(1, history$abnormal_1)
      p_2 <- p_abnormal(2, history)
      history$abnormal_2 <- result_2
      history$annual_2 <- strategy(2, history$abnormal_2)
      p_results <- stats::dbinom(result_1, 1, p_1) *
        stats::dbinom(result_2, 1, p_2)
      risk <- risk + p_results * p_death(history)
    }
  }
  return(mean(risk))
}
