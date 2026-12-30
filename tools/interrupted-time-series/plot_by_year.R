# Plot a yearly rate, with an open circle for the year that the fits leave out.
#
# `series` has one row per year, with columns `year` and `rate`.
plot_by_year <- function(series, ylab, ylim, col = "gray30", left_out = 2002) {
  graphics::par(mar = c(4, 4, 0.5, 0.5)) # nolint: undesirable_function_linter.
  plot(
    series$year, series$rate,
    pch = ifelse(series$year == left_out, 1, 19), col = col, ylim = ylim,
    xlab = "Year", ylab = ylab
  )
}
