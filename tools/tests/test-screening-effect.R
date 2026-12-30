# Tests for true_screening_effect() in tools/screening/.
# Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

folder <- testthat::test_path("..", "screening")
for (path in list.files(folder, full.names = TRUE)) {
  sys.source(path, envir = environment())
}

params <- default_screening_params()
women <- simulate_screening_cohort(500, params, seed = 1)

testthat::test_that("the effect is the difference in risk, in points", {
  annual <- true_screening_risk(women, 1, params)
  biennial <- true_screening_risk(women, 0, params)
  testthat::expect_equal(
    true_screening_effect(women, params), 100 * (annual - biennial)
  )
})

testthat::test_that("a strategy that changes no hazard has no effect", {
  params$out_annual <- 0
  testthat::expect_equal(true_screening_effect(women, params), 0)
})

testthat::test_that("the effect is the average over the women", {
  halves <- split(women, rep(1:2, each = 250))
  by_half <- vapply(halves, true_screening_effect, numeric(1), params = params)
  testthat::expect_equal(true_screening_effect(women, params), mean(by_half))
})
