# Add the line fitted to the years before `start` to a plot of a yearly rate.
#
# The line is solid over the fitted years and dashed from `start` to the last
# year. The fit leaves out the year `left_out`.
draw_trend <- function(series, start, left_out = 2002, col = "steelblue") {
  earlier <- series[series$year < start & series$year != left_out, ]
  line <- stats::lm(rate ~ year, data = earlier)
  draw <- function(from, to, lty) {
    ends <- data.frame(year = c(from, to))
    graphics::lines(
      ends$year, stats::predict(line, ends),
      lty = lty, lwd = 2, col = col
    )
  }
  draw(min(earlier$year), max(earlier$year), 1)
  draw(max(earlier$year), max(series$year), 2)
}
