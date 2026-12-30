# The IP weighted risk under a strategy, from the women who followed it.
#
# dat: one row per woman, with `id`, `death`, and her IP weight `weight`.
# rounds: one row per woman and round, with `id`, `k`, `abnormal`,
#   and `annual`.
# strategy: function(k, abnormal) that returns 1 (annual) or 0 (biennial).
#
# Returns one row: the number of followers, their unweighted and weighted
# risks, and the standard error that treats the weights as fixed.
ipw_strategy_risk <- function(dat, rounds, strategy) {
  # A woman whose choices are unknown must not count as a follower.
  stopifnot(
    !anyNA(rounds[c("id", "k", "abnormal", "annual")]),
    all(dat$id %in% rounds$id)
  )
  as_assigned <- rounds$annual == strategy(rounds$k, rounds$abnormal)
  left_strategy <- unique(rounds$id[!as_assigned])
  followers <- dat[!dat$id %in% left_strategy, ]
  weight <- followers$weight
  risk <- stats::weighted.mean(followers$death, w = weight)
  residual <- weight * (followers$death - risk)
  result <- data.frame(
    followers = nrow(followers),
    unweighted = mean(followers$death),
    weighted = risk,
    std_error = sqrt(sum(residual^2)) / sum(weight)
  )
  return(result)
}
