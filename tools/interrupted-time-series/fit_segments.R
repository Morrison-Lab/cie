# Segmented regression of a yearly rate: one line before `start`, and another
# from `start` on.
#
# `series` has one row per year, with columns `year` and `rate`. The fit leaves
# out the year `left_out`, when the event happened partway through.
#
# Returns the lm() fit. Its coefficients are the height of the first line at
# `start`, its slope, the change in height at `start`, and the change in slope.
# Its attribute "start" keeps `start` for effect_in_year().
fit_segments <- function(series, start, left_out = 2002) {
  used <- series[series$year != left_out, ]
  used$time <- used$year - start
  used$after <- as.numeric(used$year >= start)
  fit <- stats::lm(rate ~ time + after + time:after, data = used)
  attr(fit, "start") <- start
  fit
}
