# Plot the outcome of the exposed place (solid) and a comparison (dashed), with
# a dotted line at the start of the exposure.
#
# `exposed` and `comparison` are vectors named by year, and `labels` names them.
plot_by_place <- function(exposed, comparison, ylab, labels, start = 1989) {
  graphics::par(mar = c(4, 4, 0.5, 0.5)) # nolint: undesirable_function_linter.
  year <- as.numeric(names(exposed))
  colors <- c("#0072B2", "#D55E00")
  graphics::matplot(
    year, cbind(exposed, comparison),
    type = "l", lwd = 2, lty = c(1, 2), col = colors,
    ylim = c(0, max(exposed, comparison)), xlab = "Year", ylab = ylab
  )
  graphics::abline(v = start, lty = 3)
  graphics::legend(
    "bottomleft", labels,
    lwd = 2, lty = c(1, 2), col = colors, bty = "n"
  )
}
