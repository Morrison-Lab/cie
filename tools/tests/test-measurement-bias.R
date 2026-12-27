# Tests for tools/measurement-bias/, which holds the risk calculations of the
# measurement bias chapter. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

for (file in c("measured_risk.R", "corrected_risk.R")) {
  path <- testthat::test_path("..", "measurement-bias", file)
  sys.source(path, envir = environment())
}

testthat::test_that("the measured risk counts both kinds of error", {
  # 600 of 1000 people have the outcome: 570 true and 156 false reports.
  testthat::expect_equal(measured_risk(0.6, 0.95, 0.61), 0.726)
})

testthat::test_that("a perfect measurement changes nothing", {
  testthat::expect_equal(measured_risk(c(0, 0.3, 1), 1, 1), c(0, 0.3, 1))
})

testthat::test_that("the correction undoes the measurement error", {
  risks <- c(0, 0.25, 1)
  measured <- measured_risk(risks, 0.95, 0.61)
  testthat::expect_equal(corrected_risk(measured, 0.95, 0.61), risks)
})

testthat::test_that("an impossible pair of values gives a risk below 0", {
  testthat::expect_lt(corrected_risk(0.2, 0.95, 0.61), 0)
})

testthat::test_that("a measurement worse than chance is refused", {
  testthat::expect_error(corrected_risk(0.2, 0.4, 0.5))
})
