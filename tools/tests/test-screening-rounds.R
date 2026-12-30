# Tests for the cohort whose women choose a screening interval in every round,
# in tools/screening/, and for the g-formula functions in tools/gformula/.

rounds_files <- c(
  "screening/default_rounds_params.R", "screening/rounds_probabilities.R",
  "screening/simulate_screening_rounds.R", "screening/true_strategy_risk.R",
  "gformula/gformula_risk.R", "gformula/fit_rounds_models.R"
)
for (file in rounds_files) {
  sys.source(testthat::test_path("..", file), envir = environment())
}

always_annual <- function(k, abnormal) rep(1, length(abnormal))
always_biennial <- function(k, abnormal) rep(0, length(abnormal))
annual_after_abnormal <- function(k, abnormal) abnormal

testthat::test_that("a strategy sets every woman's interval", {
  cohort <- simulate_screening_rounds(
    500, strategy = annual_after_abnormal, seed = 1
  )
  testthat::expect_equal(cohort$annual_0, cohort$abnormal_0)
  testthat::expect_equal(cohort$annual_1, cohort$abnormal_1)
  testthat::expect_equal(cohort$annual_2, cohort$abnormal_2)
})

testthat::test_that("the same seed gives the same cohort", {
  testthat::expect_identical(
    simulate_screening_rounds(50, seed = 2),
    simulate_screening_rounds(50, seed = 2)
  )
})

testthat::test_that("the exact risk matches a cohort that follows a plan", {
  strategies <- list(always_annual, always_biennial, annual_after_abnormal)
  n <- 200000
  for (strategy in strategies) {
    followed <- simulate_screening_rounds(n, strategy = strategy, seed = 3)
    exact <- true_strategy_risk(followed, strategy)
    std_error <- sqrt(exact * (1 - exact) / n)
    testthat::expect_lt(abs(mean(followed$death) - exact), 4 * std_error)
  }
})

testthat::test_that("with no effect of screening, all strategies agree", {
  params <- default_rounds_params()
  params$death_annual <- 0
  cohort <- simulate_screening_rounds(1000, params = params, seed = 4)
  testthat::expect_equal(
    true_strategy_risk(cohort, always_annual, params = params),
    true_strategy_risk(cohort, always_biennial, params = params)
  )
})

testthat::test_that("the g-formula weights each sequence of results", {
  # Results are abnormal with probability 0.5 after annual, 0.2 after biennial.
  # The risk is 0.1 per abnormal result after round 0, so a woman who follows
  # her results has mean risk 0.1 * (p_1 + p_2).
  dat <- data.frame(abnormal_0 = c(0, 1))
  risk <- gformula_risk(
    dat,
    strategy = annual_after_abnormal,
    p_abnormal = function(k, history) {
      0.2 + 0.3 * history[[paste0("annual_", k - 1)]]
    },
    p_death = function(history) 0.1 * (history$abnormal_1 + history$abnormal_2)
  )
  p_1 <- c(0.2, 0.5)
  p_2 <- 0.2 + 0.3 * p_1
  testthat::expect_equal(risk, mean(0.1 * (p_1 + p_2)))
})

testthat::test_that("the g-formula sets the interval of every round", {
  # The input intervals are all annual, and the strategy must replace each one.
  # The risk has its own amount for each round, so that no round can hide.
  dat <- data.frame(
    abnormal_0 = c(0, 1), annual_0 = 1, annual_1 = 1, annual_2 = 1
  )
  risk <- gformula_risk(
    dat,
    strategy = annual_after_abnormal,
    p_abnormal = function(k, history) c(0.2, 0.4)[k],
    p_death = function(history) {
      0.1 * history$annual_0 + 0.2 * history$annual_1 + 0.4 * history$annual_2
    }
  )
  testthat::expect_equal(risk, 0.1 * 0.5 + 0.2 * 0.2 + 0.4 * 0.4)
})

testthat::test_that("the fitted models recover the exact effect", {
  cohort <- simulate_screening_rounds(200000, seed = 5)
  models <- fit_rounds_models(cohort)
  estimate <- function(strategy) {
    gformula_risk(cohort, strategy, models$p_abnormal, models$p_death)
  }
  exact <- true_strategy_risk(cohort, always_annual) -
    true_strategy_risk(cohort, always_biennial)
  estimated <- estimate(always_annual) - estimate(always_biennial)
  testthat::expect_lt(abs(estimated - exact), 0.01)
})
