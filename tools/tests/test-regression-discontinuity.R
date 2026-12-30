# Tests for tools/regression-discontinuity/, which holds the estimates of the
# regression discontinuity chapter. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

for (file in c("fit_side.R", "jump_at_cutoff.R")) {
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
