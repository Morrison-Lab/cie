# Yearly rate per 100,000 in a range of ages, with the same age mix every year.
#
# `by_age` has one row per year and five-year age group, with columns `year`,
# `ages` (such as "50-54"), `cases` and `population`. Each year's rate is the
# average of the rates of the age groups, weighted by their shares of the
# population over all the years in `by_age`. So a change in how many of the
# people are near the older end cannot change the rate.
#
# Returns one row per year, with columns `year` and `rate`.
yearly_rate <- function(by_age, from, to) {
  youngest <- as.numeric(sub("-.*", "", by_age$ages))
  used <- by_age[youngest >= from & youngest <= to, ]
  stopifnot(nrow(used) > 0)
  cases <- stats::xtabs(cases ~ year + ages, data = used)
  population <- stats::xtabs(population ~ year + ages, data = used)
  weight <- colSums(population) / sum(population)
  rate <- drop((cases / population) %*% weight)
  data.frame(
    year = as.numeric(rownames(cases)), rate = 1e5 * as.vector(rate)
  )
}
