# The three probabilities that generate the cohort of screening rounds.
#
# `dat` holds the baseline covariates fh, age and u. The other arguments are
# vectors with one value per woman, or a single value for all of them.
# Returns a list of three functions, one per kind of variable.
rounds_probabilities <- function(params) {
  abnormal <- function(dat, previous) {
    p <- stats::plogis(
      params$abn_int + params$abn_annual * previous + params$abn_u * dat$u
    )
    return(p)
  }
  annual <- function(dat, abnormal, previous) {
    p <- stats::plogis(
      params$ann_int + params$ann_abnormal * abnormal +
        params$ann_previous * previous +
        params$ann_fh * dat$fh + params$ann_age * (dat$age - 55) / 10
    )
    return(p)
  }
  death <- function(dat, n_annual) {
    p <- stats::plogis(
      params$death_int + params$death_annual * n_annual +
        params$death_u * dat$u +
        params$death_fh * dat$fh + params$death_age * (dat$age - 55) / 10
    )
    return(p)
  }
  result <- list(abnormal = abnormal, annual = annual, death = death)
  return(result)
}
