# Weights of a synthetic control for one place.
#
# `outcomes` is a matrix with one named row per place and one column per year,
# named by the year. The weights are at least 0, add up to 1, and minimize the
# sum of the squared gaps between `place` and the weighted average of the other
# rows over the years up to `last`.
#
# Returns the weights, named by place.
synthetic_weights <- function(outcomes, place, last) {
  early <- as.numeric(colnames(outcomes)) <= last
  target <- outcomes[place, early]
  # With one other place, `drop = FALSE` keeps the matrix.
  donors <- t(outcomes[rownames(outcomes) != place, early, drop = FALSE])
  n <- ncol(donors)
  cross <- crossprod(donors)
  # solve.QP() needs a matrix that can be inverted, and there can be more places
  # than years. This addition is too small to change the first three decimals.
  cross <- cross + diag(1e-8 * mean(diag(cross)), n)
  solution <- quadprog::solve.QP(
    Dmat = cross, dvec = crossprod(donors, target),
    Amat = cbind(1, diag(n)), bvec = c(1, rep(0, n)), meq = 1
  )$solution
  # Remove rounding errors just below 0.
  weights <- pmax(solution, 0) / sum(pmax(solution, 0))
  stats::setNames(weights, colnames(donors))
}
