# The exact risk of breast-cancer death by year 10 if every woman in `dat`
# followed `strategy`, averaged over the baseline covariates, the unmeasured
# tendency `u` and the first result. It is the g-formula with the probabilities
# that generated the cohort, instead of estimated ones.

# gformula_risk() is defined in tools/gformula/, and rounds_probabilities() in
# a sibling file.
# nolint start: object_usage_linter.
true_strategy_risk <- function(dat, strategy,
                               params = default_rounds_params()) {
  prob <- rounds_probabilities(params)
  risk <- gformula_risk(
    dat,
    strategy = strategy,
    p_abnormal = function(k, history) {
      prob$abnormal(history, history[[paste0("annual_", k - 1)]])
    },
    p_death = function(history) {
      prob$death(
        history, history$annual_0 + history$annual_1 + history$annual_2
      )
    }
  )
  return(risk)
}
# nolint end
