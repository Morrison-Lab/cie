# Tests for tools/selection-bias/, which the selection bias chapter uses.
# Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

for (file in c(
  "retention_probability.R", "risk_difference.R",
  "weighted_risk_difference.R", "expected_complete_case_rd.R",
  "estimates_from_stayers.R", "risk_by_history.R"
)) {
  path <- testthat::test_path("..", "selection-bias", file)
  sys.source(path, envir = environment())
}

testthat::test_that("retention depends on strategy and history together", {
  kept <- retention_probability(annual = c(1, 1, 0, 0), fh = c(1, 0, 1, 0))
  testthat::expect_equal(kept, c(0.9, 0.5, 0.4, 0.9))
})

# Ten women per strategy: 2 of 10 annual and 5 of 10 biennial screeners died.
people <- data.frame(
  annual = rep(c(1, 0), each = 10),
  died = c(rep(c(1, 0), c(2, 8)), rep(c(1, 0), c(5, 5)))
)

testthat::test_that("equal weights give the difference in proportions", {
  testthat::expect_equal(risk_difference(people), 0.2 - 0.5)
})

testthat::test_that("a weight counts a woman as that many women", {
  # The two annual deaths count 4 each: 8 of 16.
  weight <- ifelse(people$annual == 1 & people$died == 1, 4, 1)
  testthat::expect_equal(risk_difference(people, weight = weight), 0)
})

testthat::test_that("an unknown outcome is an error, not a missing estimate", {
  people$died[1] <- NA
  testthat::expect_error(risk_difference(people))
})

testthat::test_that("weights undo losses that depend on strategy and history", {
  # The hand count of the chapter, times 10 to keep every count whole:
  # the strategy has no effect, and 10% or 5% of each group die.
  cells <- data.frame(
    annual = c(1, 1, 0, 0), fh = c(1, 0, 1, 0), women = c(2000, 8000)
  )
  cells$left <- cells$women *
    (1 - retention_probability(cells$annual, cells$fh))
  cells$deaths <- cells$women * ifelse(cells$fh == 1, 0.10, 0.05)
  rows <- lapply(split(cells, seq_len(4)), function(cell) {
    keep_share <- 1 - cell$left / cell$women
    counts <- round(c(
      cell$deaths * keep_share, cell$deaths * (1 - keep_share),
      (cell$women - cell$deaths) * keep_share,
      (cell$women - cell$deaths) * (1 - keep_share)
    ))
    data.frame(
      annual = cell$annual, fh = cell$fh,
      died = rep(c(1, 1, 0, 0), counts), stayed = rep(c(1, 0, 1, 0), counts)
    )
  })
  trial <- do.call(rbind, rows)
  complete <- risk_difference(trial[trial$stayed == 1, ])
  testthat::expect_equal(complete, 38 / 580 - 44 / 800)
  weighted <- weighted_risk_difference(trial, stayed ~ annual * fh)
  testthat::expect_equal(weighted, 0, tolerance = 1e-6)
  testthat::expect_equal(
    estimates_from_stayers(trial),
    c("Complete cases" = complete, "Weighted" = weighted)
  )
  risks <- data.frame(
    fh = c(0, 1), women = c(800, 200),
    biennial = c(0.05, 0.10), annual = c(0.05, 0.10)
  )
  testthat::expect_equal(expected_complete_case_rd(risks), complete)
})

testthat::test_that("true risks go under the right strategy and history", {
  # A stand-in for the simulation's risk, which differs in all four cells.
  true_screening_risk <- function(dat, strategy, params) {
    return(mean(params$base + 0.1 * dat$fh - 0.02 * strategy))
  }
  risk_by_history <- risk_by_history
  environment(risk_by_history) <- environment()
  risks <- risk_by_history(
    data.frame(fh = c(1, 0, 0)), params = list(base = 0.05)
  )
  testthat::expect_equal(risks$fh, c(0, 1))
  testthat::expect_equal(risks$women, c(2, 1))
  testthat::expect_equal(risks$biennial, c(0.05, 0.15))
  testthat::expect_equal(risks$annual, c(0.03, 0.13))
})
