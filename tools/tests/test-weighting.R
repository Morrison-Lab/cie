# Tests for the IP weighted risk under a strategy, in tools/weighting/.

sys.source(
  testthat::test_path("..", "weighting", "ipw_strategy_risk.R"),
  envir = environment()
)

dat <- data.frame(id = 1:4, death = c(1, 0, 1, 0), weight = c(1, 3, 2, 2))
rounds <- data.frame(
  id = rep(1:4, each = 2),
  k = rep(0:1, times = 4),
  abnormal = c(0, 1, 0, 0, 1, 1, 0, 1),
  annual = c(0, 1, 0, 0, 1, 1, 1, 1)
)

testthat::test_that("only women who followed in every round count", {
  after_abnormal <- function(k, abnormal) abnormal
  result <- ipw_strategy_risk(dat, rounds, after_abnormal)
  testthat::expect_equal(result$followers, 3)
  testthat::expect_equal(result$unweighted, 2 / 3)
  testthat::expect_equal(result$weighted, (1 + 2) / (1 + 3 + 2))
  residual <- c(1, 3, 2) * (c(1, 0, 1) - 0.5)
  testthat::expect_equal(result$std_error, sqrt(sum(residual^2)) / 6)
})

testthat::test_that("a strategy can return one value for everyone", {
  result <- ipw_strategy_risk(dat, rounds, function(k, abnormal) 1)
  testthat::expect_equal(result$followers, 2)
  testthat::expect_equal(result$weighted, 2 / 4)
})

testthat::test_that("a woman with unknown choices is an error", {
  gap <- rounds
  gap$annual[3] <- NA
  testthat::expect_error(ipw_strategy_risk(dat, gap, function(k, abnormal) 1))
  testthat::expect_error(
    ipw_strategy_risk(dat, rounds[rounds$id != 4, ], function(k, abnormal) 1)
  )
})
