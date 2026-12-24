# Bias factor for one binary unmeasured confounder: the observed risk ratio
# divided by the causal risk ratio.
#
# `prev_exposed` and `prev_unexposed` are the confounder's prevalences in the
# two exposure groups. `rr_confounder` is the factor by which the confounder
# multiplies the risk of the outcome, assumed equal in both groups.
bias_factor <- function(prev_exposed, prev_unexposed, rr_confounder) {
  stopifnot(
    prev_exposed >= 0, prev_exposed <= 1,
    prev_unexposed >= 0, prev_unexposed <= 1,
    rr_confounder > 0
  )
  result <- (1 + prev_exposed * (rr_confounder - 1)) /
    (1 + prev_unexposed * (rr_confounder - 1))
  return(result)
}
