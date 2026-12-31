# The weight of each clone in each month: one over the estimated
# probability that she has not been censored so far.
#
# clones: the rows that clone_for_schedule() returns, in order of `id` and
#   `month`, with `p_screen`, the estimated probability of a screen that
#   month.
# window: the same window as for clone_for_schedule().
#
# Before the window, a clone stays if she is not screened. In its last
# month, she stays if she is. In between, she cannot be censored.
censoring_weights <- function(clones, window) {
  p_stay <- rep(1, nrow(clones))
  before <- clones$since < window[1]
  last <- clones$since >= window[2]
  p_stay[before] <- 1 - clones$p_screen[before]
  p_stay[last] <- clones$p_screen[last]
  # A running product within each woman, as a running sum of logarithms.
  running <- cumsum(log(p_stay))
  first <- which(!duplicated(clones$id))
  before_her <- c(0, running)[first]
  n_months <- diff(c(first, nrow(clones) + 1))
  weight <- exp(rep(before_her, n_months) - running)
  return(weight)
}
