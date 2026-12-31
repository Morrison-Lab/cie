# Tests for tools/instrumental-variables/, which holds the estimate of the
# instrumental variables chapter. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

path <- testthat::test_path(
  "..", "instrumental-variables", "effect_in_screened.R"
)
sys.source(path, envir = environment())

trial <- read.csv(
  testthat::test_path("..", "instrumental-variables", "screening_trial.csv"),
  row.names = "group"
)

testthat::test_that("the trial gives the published rate ratio of 0.49", {
  result <- effect_in_screened(trial)
  testthat::expect_equal(round(result$ratio, 2), 0.49)
  testthat::expect_equal(result$would_come_deaths, 47)
})

testthat::test_that("the shares and rates match the table by hand", {
  result <- effect_in_screened(trial)
  testthat::expect_equal(result$share, 20200 / 31000)
  testthat::expect_equal(result$itt, 1000 * (39 - 63) / 31000)
  testthat::expect_equal(result$other_invited, 837 / 31000)
  testthat::expect_equal(result$other_usual, 879 / 31000)
})

testthat::test_that("the subtraction and the ratio give the same effect", {
  uneven <- trial
  uneven["usual_care", ] <- c(20000, 41, 560)
  for (women in list(trial, uneven)) {
    result <- effect_in_screened(women)
    testthat::expect_equal(
      result$screened_rate - result$would_come_rate, result$effect
    )
  }
})

testthat::test_that("the interval agrees with two-stage least squares", {
  # One row per kind of woman, repeated: a trial small enough to expand.
  small <- data.frame(
    women = c(600, 400, 1000), breast_cancer = c(60, 60, 160), other = 0,
    row.names = c("screened", "declined", "usual_care")
  )
  result <- effect_in_screened(small)
  invited <- rep(c(1, 1, 0), small$women)
  screened <- rep(c(1, 0, 0), small$women)
  died <- unlist(Map(
    function(n, d) rep(c(1, 0), c(d, n - d)), small$women, small$breast_cancer
  ))
  z <- cbind(1, invited)
  x <- cbind(1, screened)
  slope <- solve(crossprod(z, x))
  estimate <- slope %*% crossprod(z, died)
  residual <- as.vector(died - x %*% estimate)
  variance <- slope %*% crossprod(z * residual) %*% t(slope)
  half <- stats::qnorm(0.975) * sqrt(variance[2, 2])
  testthat::expect_equal(result$effect, 1000 * estimate[2])
  testthat::expect_equal(result$upper, 1000 * (estimate[2] + half))
  testthat::expect_equal(result$lower, 1000 * (estimate[2] - half))
})
