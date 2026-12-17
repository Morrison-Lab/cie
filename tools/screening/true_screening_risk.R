# Exact risks under "everyone annual" and "everyone biennial", averaged over
# the covariates of `dat`. `cause` 1 is the outcome and 2 the competing death.
# `remove_competing = TRUE` sets the competing hazard to zero: the risk in a
# world where the competing event has been prevented.
# nolint start: object_usage_linter.
true_screening_risk <- function(dat, strategy, params, horizon = 120,
                                cause = 1, remove_competing = FALSE) {
  # screening_hazards() is defined in tools/screening/screening_hazards.R.
  hz <- screening_hazards(dat, strategy, seq_len(horizon), params)
  if (remove_competing && cause == 1) hz$h_comp[] <- 0
  if (remove_competing && cause == 2) hz$h_out[] <- 0
  h_cause <- if (cause == 1) hz$h_out else hz$h_comp
  surv <- matrix(
    t(apply(1 - hz$h_out - hz$h_comp, 1, cumprod)),
    nrow = nrow(hz$h_out)
  )
  surv_before <- cbind(1, surv)
  surv_before <- surv_before[, seq_len(horizon), drop = FALSE]
  risk <- mean(rowSums(h_cause * surv_before))
  return(risk)
}
# nolint end
