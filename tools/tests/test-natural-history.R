# Tests for tools/natural-history/, which simulates the cohort of the chapter
# on screening biases. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

for (file in c(
  "default_natural_history_params.R", "simulate_onset_age.R",
  "simulate_natural_history.R", "apply_screening.R",
  "compute_case_survival.R", "compute_cumulative_risk.R",
  "simulate_screening_choice.R"
)) {
  path <- testthat::test_path("..", "natural-history", file)
  sys.source(path, envir = environment())
}

screen_ages <- seq(50, 74, by = 2)
params <- default_natural_history_params()
women <- simulate_natural_history(50000, params, seed = 1)
screened <- apply_screening(women, screen_ages, params, seed = 2)
unscreened <- apply_screening(women, numeric(0), params)

testthat::test_that("the defaults are the published estimates", {
  # Ryser et al. (2022), Table 2, doi:10.7326/M21-3577.
  testthat::expect_equal(params$onset_rates, c(0.0017, 0.0029, 0.0035))
  testthat::expect_equal(params$mean_sojourn, 6.6)
  testthat::expect_equal(params$nonprogressive, 0.045)
  testthat::expect_equal(params$sensitivity, 0.814)
})

testthat::test_that("women enter alive, undiagnosed, at age 50", {
  testthat::expect_true(all(women$other_death > 50))
  testthat::expect_true(all(women$clinical > 50))
})

testthat::test_that("without a survival gain, screening changes no death", {
  testthat::expect_equal(screened$death, unscreened$death)
  testthat::expect_equal(screened$cause, unscreened$cause)
})

testthat::test_that("with a survival gain, no death comes earlier", {
  gain <- default_natural_history_params(survival_gain = 1.5)
  helped <- apply_screening(women, screen_ages, gain, seed = 2)
  testthat::expect_true(all(helped$death >= unscreened$death))
  gained <- helped$route == "screen" & is.finite(women$clinical)
  testthat::expect_equal(
    (helped$cancer_death - women$clinical)[gained],
    1.5 * (women$cancer_death - women$clinical)[gained]
  )
  testthat::expect_equal(
    helped$cancer_death[!gained], women$cancer_death[!gained]
  )
})

testthat::test_that("a screen finds a cancer in its preclinical phase", {
  found <- screened[screened$route == "screen", ]
  testthat::expect_true(all(found$onset <= found$screen_age))
  testthat::expect_true(all(found$clinical > found$screen_age))
  testthat::expect_true(all(found$other_death > found$screen_age))
})

testthat::test_that("screening never delays or prevents a diagnosis", {
  testthat::expect_true(all(screened$diagnosis <= unscreened$diagnosis))
})

testthat::test_that("overdiagnosis is near the published estimate", {
  # 15.4% of screen-detected cancers, 95% prediction interval 9.4% to 26.5%
  # (Ryser et al. 2022, doi:10.7326/M21-3577).
  found <- screened$route == "screen"
  share <- mean(is.infinite(unscreened$diagnosis[found]))
  testthat::expect_gt(share, 0.094)
  testthat::expect_lt(share, 0.265)
})

testthat::test_that("case survival ignores deaths from other causes", {
  cases <- data.frame(
    cancer_death = c(62, 75, Inf),
    death = c(62, 65, 80)
  )
  survival <- compute_case_survival(cases, start = rep(60, 3), years = c(1, 10))
  testthat::expect_equal(survival, c(1, 2 / 3))
})

testthat::test_that("cumulative risk is per 1000 women", {
  risk <- compute_cumulative_risk(c(51, 60, Inf, Inf), ages = c(50, 55, 100))
  testthat::expect_equal(risk, c(0, 250, 500))
})

testthat::test_that("screened women live longer only through health", {
  cohort <- simulate_screening_choice(100000, screen_ages, seed = 3)
  dead <- cohort$death <= 60
  crude <- mean(dead[cohort$screened == 1]) / mean(dead[cohort$screened == 0])
  testthat::expect_lt(crude, 0.9)
  for (value in c(0, 1)) {
    group <- cohort$health_conscious == value
    ratio <- mean(dead[group & cohort$screened == 1]) /
      mean(dead[group & cohort$screened == 0])
    testthat::expect_equal(ratio, 1, tolerance = 0.12)
  }
})

testthat::test_that("onset ages follow the rates by age", {
  onset <- withr::with_seed(4, simulate_onset_age(400000, params))
  by_55 <- 1 - exp(-15 * params$onset_rates[1])
  by_65 <- 1 - exp(-15 * params$onset_rates[1] - 10 * params$onset_rates[2])
  by_75 <- 1 - exp(-sum(c(15, 10, 10) * params$onset_rates))
  testthat::expect_true(all(onset >= 40))
  testthat::expect_equal(mean(onset <= 55), by_55, tolerance = 0.03)
  testthat::expect_equal(mean(onset <= 65), by_65, tolerance = 0.03)
  testthat::expect_equal(mean(onset <= 75), by_75, tolerance = 0.03)
})

testthat::test_that("sojourn times and survival follow the parameters", {
  # From age 40, before any cancer can arise, so that the entry condition
  # does not select on the sojourn time.
  all_women <- simulate_natural_history(
    400000, params,
    start_age = 40, seed = 5
  )
  cancers <- all_women[is.finite(all_women$onset), ]
  progressive <- cancers[is.finite(cancers$sojourn), ]
  testthat::expect_equal(
    mean(is.infinite(cancers$sojourn)), params$nonprogressive,
    tolerance = 0.1
  )
  testthat::expect_equal(
    mean(progressive$sojourn), params$mean_sojourn,
    tolerance = 0.03
  )
  # Time to death is proportional to the sojourn time, for short and long ones.
  ratio <- (progressive$cancer_death - progressive$clinical) /
    progressive$sojourn
  long <- progressive$sojourn > params$mean_sojourn
  for (group in list(long, !long)) {
    testthat::expect_equal(
      mean(ratio[group]), params$survival_ratio,
      tolerance = 0.05
    )
  }
})

testthat::test_that("one screen finds the share its sensitivity gives", {
  once <- apply_screening(women, 60, params, seed = 6)
  detectable <- women$onset <= 60 & women$clinical > 60 &
    women$other_death > 60
  testthat::expect_equal(
    mean(once$route[detectable] == "screen"), params$sensitivity,
    tolerance = 0.05
  )
  testthat::expect_false(any(once$route[!detectable] == "screen"))
})

testthat::test_that("deaths from other causes follow their hazard", {
  gompertz_risk <- function(rate, years) {
    growth <- params$other_growth
    return(1 - exp(-rate * (exp(growth * years) - 1) / growth))
  }
  testthat::expect_equal(
    mean(women$other_death <= 70), gompertz_risk(params$other_rate, 20),
    tolerance = 0.05
  )
  cohort <- simulate_screening_choice(200000, screen_ages, seed = 7)
  rates <- c(0.004, 0.002)
  joined <- tapply(cohort$screened, cohort$health_conscious, mean)
  testthat::expect_equal(c(joined), c("0" = 0.3, "1" = 0.7), tolerance = 0.03)
  for (value in c(0, 1)) {
    group <- cohort$health_conscious == value
    testthat::expect_equal(
      mean(cohort$other_death[group] <= 70),
      gompertz_risk(rates[value + 1], 20),
      tolerance = 0.05
    )
  }
})
