# The weighted percentage of people with y = 1, and its standard error, for a
# group within a stratified survey.
#
# The survey samples people within strata, so the variance of a weighted mean is
# the sum over strata of the variance of its linearized terms (Taylor
# linearization, as in survey::svymean()). `stratum_size` is a named count of
# the people in each stratum, inside and outside the group. A stratum with one
# person has no variance of its own and adds nothing, like the survey package's
# option survey.lonely.psu = "certainty".
weighted_percent <- function(y, weight, stratum, stratum_size) {
  p <- stats::weighted.mean(y, weight)
  term <- weight * (y - p) / sum(weight)
  stratum <- as.character(stratum)
  # People outside the group have terms equal to 0 in every stratum.
  total <- tapply(term, stratum, sum)
  squares <- tapply(term^2, stratum, sum)
  n <- as.vector(stratum_size[names(total)])
  several <- n > 1
  variance <- sum((n / (n - 1) * (squares - total^2 / n))[several])
  c(percent = 100 * p, se = 100 * sqrt(variance))
}
