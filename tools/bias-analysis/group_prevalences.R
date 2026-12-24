# Prevalence of a binary trait in each of two groups, from its overall
# prevalence, the share of people in the first group, and the odds ratio
# comparing the first group with the second.
group_prevalences <- function(overall, share_first, odds_ratio) {
  stopifnot(
    overall > 0, overall < 1,
    share_first > 0, share_first < 1,
    odds_ratio > 0
  )
  first_from_second <- function(second) {
    stats::plogis(stats::qlogis(second) + log(odds_ratio))
  }
  excess <- function(second) {
    share_first * first_from_second(second) +
      (1 - share_first) * second - overall
  }
  second <- stats::uniroot(excess, c(1e-6, 1 - 1e-6), tol = 1e-10)$root
  result <- c(first = first_from_second(second), second = second)
  return(result)
}
