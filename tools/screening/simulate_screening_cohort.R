# A small simulated screening cohort for the chapters on target trial
# emulation, IP weighting, competing events and negative controls.
#
# Every number it produces is simulated. The data-generating model is a toy
# version of a comparison of two screening strategies ("annual" against
# "biennial"): baseline covariates affect which strategy a person follows and
# also the monthly hazards of the outcome and of a competing death, so the
# crude comparison is confounded and the true effects are known exactly.

# default_screening_params() and screening_hazards() are defined in the
# sibling files of tools/screening/, which the chapters source together.
# nolint start: object_usage_linter.
simulate_screening_cohort <- function(n, params = default_screening_params(),
                                      horizon = 120, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  dat <- data.frame(
    id = seq_len(n),
    fh = stats::rbinom(n, 1, 0.15),
    age = stats::runif(n, 40, 74),
    u = stats::rbinom(n, 1, 0.5)
  )
  lp <- params$ps_int + params$ps_fh * dat$fh +
    params$ps_age * (dat$age - 55) / 10 + params$ps_u * (dat$u - 0.5)
  dat$annual <- stats::rbinom(n, 1, stats::plogis(lp))
  months <- seq_len(horizon)
  hz <- screening_hazards(dat, NULL, months, params)
  dat$time <- horizon
  dat$event <- 0L
  alive <- rep(TRUE, n)
  for (m in months) {
    draw <- stats::runif(n)
    out_now <- alive & draw < hz$h_out[, m]
    comp_now <- alive & !out_now & draw < hz$h_out[, m] + hz$h_comp[, m]
    dat$time[out_now | comp_now] <- m
    dat$event[out_now] <- 1L
    dat$event[comp_now] <- 2L
    alive <- alive & !out_now & !comp_now
  }
  return(dat)
}
# nolint end
