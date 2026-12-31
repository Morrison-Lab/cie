# Add the line fitted to the years before `start` to a plot of a yearly rate.
#
# The line is solid over the fitted years, and dashed from the last of them to
# the last year of `series`. The fit leaves out the year `left_out`. Returns
# the ends of both parts, invisibly.
draw_trend <- function(series, start, left_out = 2002, col = "steelblue") {
  earlier <- series[series$year < start & series$year != left_out, ]
  line <- stats::lm(rate ~ year, data = earlier)
  draw <- function(from, to, lty) {
    ends <- data.frame(year = c(from, to))
    ends$rate <- unname(stats::predict(line, ends))
    graphics::lines(ends$year, ends$rate, lty = lty, lwd = 2, col = col)
    ends
  }
  invisible(list(
    solid = draw(min(earlier$year), max(earlier$year), 1),
    dashed = draw(max(earlier$year), max(series$year), 2)
  ))
}
