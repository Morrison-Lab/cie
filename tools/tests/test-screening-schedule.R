# Tests for the monthly screening cohort and its clones. The functions are in
# the folder tools/screening-schedule.

for (f in list.files(
  testthat::test_path("..", "screening-schedule"),
  full.names = TRUE
)) {
  sys.source(f, envir = environment())
}

# Woman 1 is screened in month 2. Woman 2 is not screened, and dies in month 3.
dat <- data.frame(
  id = c(1, 1, 1, 1, 2, 2, 2),
  month = c(1, 2, 3, 4, 1, 2, 3),
  since = c(1, 2, 1, 2, 1, 2, 3),
  abnormal = 0,
  fh = 0,
  screened = c(0, 1, 0, 0, 0, 0, 0),
  died = c(0, 0, 0, 0, 0, 0, 1),
  p_screen = c(0.2, 0.5, 0.2, 0.5, 0.2, 0.5, 0.25)
)

testthat::test_that("a clone is censored in the month that breaks the window", {
  early <- clone_for_schedule(dat, window = c(2, 3))
  testthat::expect_equal(early$month[early$id == 1], 1:4)
  testthat::expect_equal(early$censored[early$id == 1], c(0, 0, 0, 0))
  testthat::expect_equal(early$censored[early$id == 2], c(0, 0, 1))
  late <- clone_for_schedule(dat, window = c(3, 4))
  testthat::expect_equal(late$censored[late$id == 1], c(0, 1))
  testthat::expect_equal(late$censored[late$id == 2], c(0, 0, 0))
})

testthat::test_that("weights use only the months that could censor", {
  window <- c(2, 3)
  clones <- clone_for_schedule(dat, window)
  weight <- censoring_weights(clones, window)
  testthat::expect_equal(
    weight[clones$id == 1],
    1 / c(0.8, 0.8, 0.8^2, 0.8^2)
  )
  # The weight starts again with each woman, and month 3 must have a screen.
  testthat::expect_equal(
    weight[clones$id == 2],
    1 / c(0.8, 0.8, 0.8 * 0.25)
  )
})

testthat::test_that("the risk curve leaves out censored clones", {
  clones <- clone_for_schedule(dat, window = c(3, 4))
  curve <- clone_risk_curve(clones)
  testthat::expect_equal(curve$month, 1:3)
  testthat::expect_equal(curve$risk, c(0, 0, 1))
  weighted <- clone_risk_curve(
    data.frame(month = 1, died = c(1, 0), censored = 0),
    weight = c(1, 3)
  )
  testthat::expect_equal(weighted$risk, 0.25)
})

testthat::test_that("the fitted probabilities match a model on the rows", {
  cohort <- simulate_screening_months(500, seed = 1)
  by_row <- stats::glm(
    screened ~ factor(pmin(since, 28)) + abnormal + fh,
    family = stats::binomial, data = cohort
  )
  testthat::expect_equal(
    fit_screen_probability(cohort),
    unname(stats::fitted(by_row)),
    tolerance = 1e-5
  )
})

testthat::test_that("the exact risk matches a cohort that has to follow", {
  # Whatever happens, a woman is screened in month 3, so everyone follows.
  params <- default_schedule_params()
  params$horizon <- 12
  params$death_int <- -4
  params$screen_base <- c(-50, -50, 50)
  followers <- simulate_screening_months(40000, params, seed = 1)
  exact <- true_schedule_risk(c(3, 3), params)
  observed <- sum(followers$died) / 40000
  std_error <- sqrt(observed * (1 - observed) / 40000)
  testthat::expect_lt(abs(observed - exact[12]), 4 * std_error)
})

testthat::test_that("the exact risk matches a cohort that follows a window", {
  # Nobody is screened before month 9, and everybody is by month 15.
  params <- default_schedule_params()
  forced <- params
  forced$screen_base <- c(rep(-50, 8), params$screen_base[9:14], 50)
  followers <- simulate_screening_months(40000, forced, seed = 1)
  exact <- true_schedule_risk(c(9, 15), params)
  observed <- sum(followers$died) / 40000
  std_error <- sqrt(observed * (1 - observed) / 40000)
  testthat::expect_lt(abs(observed - exact[48]), 4 * std_error)
})

testthat::test_that("a screening effect of zero gives equal risks", {
  params <- default_schedule_params()
  params$death_since <- 0
  testthat::expect_equal(
    true_schedule_risk(c(9, 15), params),
    true_schedule_risk(c(21, 27), params)
  )
})

testthat::test_that("the bootstrap counts a woman once per draw", {
  cohort <- simulate_screening_months(400, seed = 1)
  windows <- list(annual = c(9, 15))
  set.seed(5)
  drawn <- sample.int(400, 400, replace = TRUE)
  copies <- lapply(seq_along(drawn), function(i) {
    rows <- cohort[cohort$id == drawn[i], ]
    rows$id <- i
    return(rows)
  })
  copies <- do.call(rbind, copies)
  copies$p_screen <- fit_screen_probability(copies)
  clones <- clone_for_schedule(copies, windows$annual)
  curve <- clone_risk_curve(clones, censoring_weights(clones, windows$annual))
  boot <- bootstrap_schedule_risks(cohort, windows, n_boot = 1, seed = 5)
  testthat::expect_equal(
    as.vector(boot), utils::tail(curve$risk, 1), tolerance = 1e-6
  )
})
