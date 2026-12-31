# The three probabilities that generate the monthly screening cohort.
#
# `since` is the number of months since the last screen, `abnormal` is the
# result of that screen, and `fh` and `u` are baseline covariates.
# Returns a list of three functions, one per kind of variable.
schedule_probabilities <- function(params) {
  screen <- function(since, abnormal, fh) {
    base <- params$screen_base[pmin(since, length(params$screen_base))]
    p <- stats::plogis(
      base + params$screen_abnormal * abnormal + params$screen_fh * fh
    )
    return(p)
  }
  abnormal <- function(u) {
    p <- stats::plogis(params$abn_int + params$abn_u * u)
    return(p)
  }
  death <- function(since, u, fh) {
    p <- stats::plogis(
      params$death_int + params$death_since * since / 12 +
        params$death_u * u + params$death_fh * fh
    )
    return(p)
  }
  result <- list(screen = screen, abnormal = abnormal, death = death)
  return(result)
}
