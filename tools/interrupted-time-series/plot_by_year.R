# Plot a yearly rate, with an open circle for the year that the fits leave out.
#
# `series` has one row per year, with columns `year` and `rate`. With `add`,
# the points go onto the plot that is already there. Returns the plotting symbol
# of each year, invisibly.
plot_by_year <- function(series, ylab, ylim, col = "gray30", left_out = 2002,
                         add = FALSE) {
  if (!add) {
    margins <- c(4, 4, 0.5, 0.5)
    graphics::par(mar = margins) # nolint: undesirable_function_linter.
    plot(range(series$year), ylim, type = "n", xlab = "Year", ylab = ylab)
  }
  shape <- ifelse(series$year == left_out, 1, 19)
  graphics::points(series$year, series$rate, pch = shape, col = col)
  invisible(stats::setNames(shape, series$year))
}
