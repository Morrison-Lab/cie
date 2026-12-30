# Risk of an event by each age in `ages`, per 1000 women, where `event_age`
# holds the age at the event for every woman (`Inf` if it never happens).
compute_cumulative_risk <- function(event_age, ages) {
  risk <- numeric(length(ages))
  for (i in seq_along(ages)) {
    risk[i] <- 1000 * mean(event_age <= ages[i])
  }
  return(risk)
}
