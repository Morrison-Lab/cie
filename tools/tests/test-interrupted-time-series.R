# Tests for tools/interrupted-time-series/, which holds the estimates of the
# interrupted time series chapter. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

for (file in c("fit_segments.R", "effect_in_year.R")) {
  path <- testthat::test_path("..", "interrupted-time-series", file)
  sys.source(path, envir = environment())
}

# Rates near two known lines: the second starts 20 lower in 2003, and the gap
# closes by 3 a year. The small waves are not a line, so the fit has residuals.
two_lines <- function(wave = 0) {
  year <- 1995:2010
  time <- year - 2003
  data.frame(
    year = year,
    rate = 300 - 2 * time + (year >= 2003) * (3 * time - 20) + wave * sin(year)
  )
}

testthat::test_that("the gap between two known lines is recovered", {
  fit <- fit_segments(two_lines(wave = 1e-6), start = 2003)
  for (year in c(2003, 2008)) {
    effect <- effect_in_year(fit, year, start = 2003)
    testthat::expect_equal(
      effect[["estimate"]], 3 * (year - 2003) - 20,
      tolerance = 1e-5
    )
  }
})

testthat::test_that("the year of the event is not used", {
  changed <- two_lines(wave = 1)
  changed$rate[changed$year == 2002] <- 999
  testthat::expect_equal(
    stats::coef(fit_segments(changed, 2003)),
    stats::coef(fit_segments(two_lines(wave = 1), 2003))
  )
})

testthat::test_that("the interval in the first year agrees with confint()", {
  fit <- fit_segments(two_lines(wave = 1), start = 2003)
  effect <- effect_in_year(fit, 2003, start = 2003)
  testthat::expect_equal(
    unname(effect[c("lower", "upper")]),
    unname(stats::confint(fit)["after", ])
  )
})

testthat::test_that("a year before the start is refused", {
  fit <- fit_segments(two_lines(wave = 1), start = 2003)
  testthat::expect_error(effect_in_year(fit, 2001, start = 2003))
})
