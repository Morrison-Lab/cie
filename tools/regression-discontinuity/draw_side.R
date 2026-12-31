# Add the curve that fit_side() fits on one side of the cutoff to a plot.
#
# The curve is solid over the ages that the fit uses, and dashed over the part
# that carries it to the cutoff. Returns the points of both parts, invisibly.
# nolint start: object_usage_linter. fit_side() is in the sibling file.
draw_side <- function(by_age, outcome, above, bandwidth, degree = 1,
                      cutoff = 40, col = "steelblue") {
  fit <- fit_side(by_age, outcome, above, bandwidth, degree, cutoff)
  height <- function(distance) {
    as.vector(outer(distance, 0:degree, `^`) %*% fit$coefficients)
  }
  ends <- if (above) c(1.5, bandwidth + 0.5) else c(0.5 - bandwidth, -0.5)
  solid <- seq(ends[1], ends[2], length.out = 100)
  dashed <- seq(0, if (above) ends[1] else ends[2], length.out = 50)
  graphics::lines(cutoff + solid, height(solid), lwd = 2, col = col)
  graphics::lines(cutoff + dashed, height(dashed), lwd = 2, lty = 2, col = col)
  invisible(list(
    solid = data.frame(age = cutoff + solid, height = height(solid)),
    dashed = data.frame(age = cutoff + dashed, height = height(dashed))
  ))
}
# nolint end
