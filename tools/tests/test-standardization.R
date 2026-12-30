# Tests for tools/standardization/, which holds the estimators of the
# standardization chapter. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

for (file in c("gformula_risks.R", "ipw_risks.R", "aipw_risks.R")) {
  path <- testthat::test_path("..", "standardization", file)
  sys.source(path, envir = environment())
}

# 200 people in two strata. The strategy is more common in the stratum with
# the higher risk, so the crude comparison is confounded.
counts <- data.frame(
  z = c(0, 0, 1, 1),
  annual = c(0, 1, 0, 1),
  people = c(80, 20, 40, 60),
  deaths = c(16, 2, 24, 30)
)
people <- counts[rep(seq_len(nrow(counts)), counts$people), ]
people$died <- unlist(Map(
  function(n, d) rep(c(1, 0), c(d, n - d)), counts$people, counts$deaths
))

# By hand: the strata have 100 people each, with risks 0.2 and 0.6 under
# biennial and 0.1 and 0.5 under annual.
by_hand <- c(biennial = 0.4, annual = 0.3)

saturated_outcome <- died ~ annual * z
saturated_strategy <- annual ~ z

testthat::test_that("the g-formula averages the stratum risks", {
  testthat::expect_equal(gformula_risks(people, saturated_outcome), by_hand)
})

testthat::test_that("IP weighting gives the standardized risks", {
  testthat::expect_equal(ipw_risks(people, saturated_strategy), by_hand)
})

testthat::test_that("AIPW is right when either model is right", {
  wrong_outcome <- died ~ annual
  wrong_strategy <- annual ~ 1
  testthat::expect_equal(
    aipw_risks(people, saturated_outcome, wrong_strategy), by_hand
  )
  testthat::expect_equal(
    aipw_risks(people, wrong_outcome, saturated_strategy), by_hand
  )
})

testthat::test_that("AIPW is confounded when both models omit the stratum", {
  crude <- c(biennial = 40 / 120, annual = 32 / 80)
  testthat::expect_equal(
    aipw_risks(people, died ~ annual, annual ~ 1), crude
  )
})
