# Tests for tools/synthetic-control/, which holds the estimates of the synthetic
# control chapter. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

for (file in c("synthetic_weights.R", "gap_by_year.R", "gap_ratio.R")) {
  path <- testthat::test_path("..", "synthetic-control", file)
  sys.source(path, envir = environment())
}

# Four places over ten years. "mix" is 0.3 of a and 0.7 of b until year 6, and
# 5 lower afterward.
places <- local({
  year <- 1:10
  a <- 100 + 3 * year
  b <- 80 - year + 4 * sin(year)
  c <- 60 + 5 * cos(year)
  mix <- 0.3 * a + 0.7 * b - 5 * (year > 6)
  outcomes <- rbind(a = a, b = b, c = c, mix = mix)
  colnames(outcomes) <- year
  outcomes
})

testthat::test_that("the weights of a known mixture are recovered", {
  weights <- synthetic_weights(places, "mix", last = 6)
  testthat::expect_equal(weights, c(a = 0.3, b = 0.7, c = 0), tolerance = 1e-3)
})

testthat::test_that("the weights are a weighted average for every place", {
  for (place in rownames(places)) {
    weights <- synthetic_weights(places, place, last = 6)
    testthat::expect_equal(sum(weights), 1)
    testthat::expect_true(all(weights >= 0))
    testthat::expect_false(place %in% names(weights))
  }
})

testthat::test_that("a place above all others gets the highest one", {
  # a is above b, c and mix in every year, and mix is the highest of those.
  weights <- synthetic_weights(places, "a", last = 6)
  testthat::expect_equal(weights[["mix"]], 1, tolerance = 1e-6)
})

testthat::test_that("the gap is the known change", {
  gap <- gap_by_year(places, "mix", last = 6)
  testthat::expect_equal(unname(gap), rep(c(0, -5), c(6, 4)), tolerance = 0.01)
})

testthat::test_that("the ratio divides the later gaps by the earlier ones", {
  gap <- c(`1` = 1, `2` = -1, `3` = 2, `4` = 4)
  testthat::expect_equal(gap_ratio(gap, last = 2), (4 + 16) / 2)
})
