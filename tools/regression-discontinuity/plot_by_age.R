# Plot a percentage by year of age, with a line at the age cutoff.
#
# Draws each year of age at its middle. The year that starts at the cutoff is
# an open circle, because the fits leave it out.
plot_by_age <- function(by_age, outcome, ylab, ylim, cutoff = 40) {
  graphics::par(mar = c(4, 4, 0.5, 0.5)) # nolint: undesirable_function_linter.
  shape <- ifelse(by_age$age == cutoff, 1, 19)
  plot(
    by_age$age + 0.5, by_age[[outcome]],
    pch = shape, col = "gray30", ylim = ylim, xlab = "Age (years)", ylab = ylab
  )
  graphics::abline(v = cutoff, lty = 3)
}
