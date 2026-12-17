# A small simulated screening cohort for the chapters on target trial
# emulation, IP weighting, competing events and negative controls.
#
# Every number it produces is simulated. The data-generating model is a toy
# version of a comparison of two screening strategies ("annual" against
# "biennial"): baseline covariates affect which strategy a person follows and
# also the monthly hazards of the outcome and of a competing death, so the
# crude comparison is confounded and the true effects are known exactly.

screening_hazards <- function(dat, strategy, months, params) {
  annual <- if (is.null(strategy)) dat$annual else rep(strategy, nrow(dat))
  age_c <- (dat$age - 55) / 10
  base_out <- params$out_int + params$out_fh * dat$fh +
    params$out_age * age_c + params$out_annual * annual +
    params$out_u * dat$u
  base_comp <- params$comp_int + params$comp_age * age_c +
    params$comp_u * dat$u
  month_term <- params$out_month * log1p(months)
  h_out <- stats::plogis(outer(base_out, month_term, `+`))
  h_comp <- stats::plogis(outer(base_comp, rep(0, length(months)), `+`))
  result <- list(h_out = h_out, h_comp = h_comp)
  return(result)
}

default_screening_params <- function(confounding_u = 0) {
  params <- list(
    ps_int = -0.6, ps_fh = 2.0, ps_age = 0.5, ps_u = confounding_u,
    out_int = -7.6, out_fh = 1.2, out_age = 0.5, out_annual = -0.35,
    out_u = -0.6,
    out_month = 0.15,
    comp_int = -6.2, comp_age = 0.9, comp_u = -0.8
  )
  return(params)
}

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

# Exact risks under "everyone annual" and "everyone biennial", averaged over
# the covariates of `dat`. `cause` 1 is the outcome and 2 the competing death.
# `remove_competing = TRUE` sets the competing hazard to zero: the risk in a
# world where the competing event has been prevented.
true_screening_risk <- function(dat, strategy, params, horizon = 120,
                                cause = 1, remove_competing = FALSE) {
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

# One row per person per month at risk, for pooled logistic hazard models.
expand_person_months <- function(dat) {
  rows <- rep(seq_len(nrow(dat)), dat$time)
  pm <- dat[rows, ]
  pm$month <- sequence(dat$time)
  last <- pm$month == pm$time
  pm$y_out <- as.integer(last & pm$event == 1L)
  pm$y_comp <- as.integer(last & pm$event == 2L)
  rownames(pm) <- NULL
  return(pm)
}
