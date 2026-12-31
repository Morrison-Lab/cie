# Tests for tools/interrupted-time-series/, which holds the estimates of the
# interrupted time series chapter. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

functions <- c(
  "yearly_rate", "fit_segments", "effect_in_year", "plot_by_year", "draw_trend"
)
for (name in functions) {
  path <- testthat::test_path(
    "..", "interrupted-time-series", paste0(name, ".R")
  )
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
    effect <- effect_in_year(fit, year)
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

testthat::test_that("the interval agrees with confint() at any year", {
  series <- two_lines(wave = 1)
  fit <- fit_segments(series, start = 2003)
  for (year in c(2003, 2008)) {
    # With time counted from `year`, the change in height is the effect then.
    centered <- series[series$year != 2002, ]
    centered$time <- centered$year - year
    centered$after <- as.numeric(centered$year >= 2003)
    reference <- stats::lm(rate ~ time * after, data = centered)
    testthat::expect_equal(
      unname(effect_in_year(fit, year)[c("lower", "upper")]),
      unname(stats::confint(reference)["after", ])
    )
  }
})

testthat::test_that("a change in the age mix does not change the rate", {
  by_age <- data.frame(
    year = rep(c(2000, 2001), each = 3),
    ages = rep(c("45-49", "50-54", "55-59"), 2),
    cases = c(7, 100, 1200, 9, 300, 400),
    population = c(1e5, 1e5, 6e5, 1e5, 3e5, 2e5)
  )
  rates <- yearly_rate(by_age, 50, 59)
  # The rates are 100 and 200 per 100,000 in both years, and the weights are
  # 4/12 and 8/12.
  testthat::expect_equal(rates$rate, c(500, 500) / 3)
  testthat::expect_equal(rates$year, c(2000, 2001))
})

testthat::test_that("a year before the start is refused", {
  fit <- fit_segments(two_lines(wave = 1), start = 2003)
  testthat::expect_error(effect_in_year(fit, 2001))
})

testthat::test_that("the drawn trend follows the first line to the last year", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  series <- two_lines()
  shapes <- plot_by_year(series, "Rate", c(0, 350))
  # Only the year that the fit leaves out is an open circle (symbol 1).
  testthat::expect_identical(names(shapes)[shapes == 1], "2002")
  testthat::expect_true(all(shapes[names(shapes) != "2002"] == 19))
  # A wrong rate in that year must not move the line.
  series$rate[series$year == 2002] <- 999
  trend <- draw_trend(series, start = 2003)
  testthat::expect_equal(trend$solid$year, c(1995, 2001))
  testthat::expect_equal(trend$dashed$year, c(2001, 2010))
  for (part in trend) {
    testthat::expect_equal(part$rate, 300 - 2 * (part$year - 2003))
  }
})
