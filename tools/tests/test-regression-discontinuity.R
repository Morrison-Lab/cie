# Tests for tools/regression-discontinuity/, which holds the estimates of the
# regression discontinuity chapter. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

for (file in c(
  "fit_side.R", "jump_at_cutoff.R", "draw_side.R", "plot_by_age.R",
  "weighted_percent.R"
)) {
  path <- testthat::test_path("..", "regression-discontinuity", file)
  sys.source(path, envir = environment())
}

# Percentages on two known lines that differ by 20 points at age 40.
two_lines <- function() {
  age <- 30:50
  distance <- age + 0.5 - 40
  data.frame(
    age = age,
    share = 10 + 0.5 * distance + (age >= 40) * (20 + distance),
    share_se = 1 + (age %% 3)
  )
}

testthat::test_that("the jump between two known lines is recovered", {
  for (bandwidth in c(3, 10)) {
    jump <- jump_at_cutoff(two_lines(), "share", bandwidth)
    testthat::expect_equal(jump[["estimate"]], 20)
  }
})

testthat::test_that("the year that starts at the cutoff is not used", {
  changed <- two_lines()
  changed$share[changed$age == 40] <- 99
  testthat::expect_equal(
    jump_at_cutoff(changed, "share", 5), jump_at_cutoff(two_lines(), "share", 5)
  )
})

testthat::test_that("the fit agrees with lm()", {
  by_age <- two_lines()
  by_age$share <- by_age$share + sin(by_age$age)
  below <- by_age[by_age$age %in% 34:39, ]
  below$distance <- below$age + 0.5 - 40
  reference <- stats::lm(
    share ~ distance + I(distance^2),
    data = below, weights = 1 / share_se^2
  )
  fit <- fit_side(by_age, "share", FALSE, 6, degree = 2)
  testthat::expect_equal(fit$coefficients, unname(stats::coef(reference)))
  unscaled <- summary(reference)$cov.unscaled
  testthat::expect_equal(fit$covariance, unname(unscaled))
})

testthat::test_that("a bandwidth beyond the data is refused", {
  testthat::expect_error(jump_at_cutoff(two_lines(), "share", 11))
})

testthat::test_that("the drawn curves follow the lines and meet the cutoff", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  plot_by_age(two_lines(), "share", "Share (%)", c(0, 50))
  below <- draw_side(two_lines(), "share", FALSE, bandwidth = 5)
  above <- draw_side(two_lines(), "share", TRUE, bandwidth = 5)
  testthat::expect_equal(below$solid$height, 10 + 0.5 * (below$solid$age - 40))
  testthat::expect_equal(above$solid$height, 30 + 1.5 * (above$solid$age - 40))
  testthat::expect_equal(range(below$solid$age), c(35.5, 39.5))
  testthat::expect_equal(range(above$solid$age), c(41.5, 45.5))
  testthat::expect_equal(below$dashed$height[below$dashed$age == 40], 10)
  testthat::expect_equal(above$dashed$height[above$dashed$age == 40], 30)
})

testthat::test_that("the standard error is the stratified linearized one", {
  survey <- data.frame(
    y = c(1, 0, 1, 1, 0, 1, 0, 0, 1),
    weight = c(2, 1, 3, 1, 2, 2, 1, 4, 5),
    stratum = c(1, 1, 1, 1, 2, 2, 2, 2, 3),
    chosen = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE)
  )
  group <- survey[survey$chosen, ]
  result <- weighted_percent(
    group$y, group$weight, group$stratum, table(survey$stratum)
  )
  p <- sum(group$y * group$weight) / sum(group$weight)
  testthat::expect_equal(result[["percent"]], 100 * p)
  # The same variance from the whole survey, with 0 for people left out.
  # The third stratum has one person, so it adds nothing.
  term <- survey$chosen * survey$weight * (survey$y - p) / sum(group$weight)
  variance <- 4 * stats::var(term[1:4]) + 4 * stats::var(term[5:8])
  testthat::expect_equal(result[["se"]], 100 * sqrt(variance))
})
