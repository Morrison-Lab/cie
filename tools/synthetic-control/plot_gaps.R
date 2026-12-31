# Plot the gap of every place from its synthetic control, one line per place,
# with `place` dark and a dotted line at the start of the exposure.
#
# `gaps` is a matrix with one named row per place and one column per year.
plot_gaps <- function(gaps, place, ylim, start = 1989) {
  graphics::par(mar = c(4, 4, 0.5, 0.5)) # nolint: undesirable_function_linter.
  year <- as.numeric(colnames(gaps))
  graphics::matplot(
    year, t(gaps),
    type = "l", lty = 1, col = "gray60", ylim = ylim,
    xlab = "Year", ylab = "Gap (packs per person)"
  )
  graphics::lines(year, gaps[place, ], lwd = 3)
  graphics::abline(v = start, lty = 3)
}
