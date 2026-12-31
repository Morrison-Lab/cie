# Tests for tools/synthetic-control/, which holds the estimates of the synthetic
# control chapter. Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

functions <- c(
  "synthetic_weights", "gap_by_year", "gap_ratio", "plot_by_place", "plot_gaps"
)
for (name in functions) {
  path <- testthat::test_path("..", "synthetic-control", paste0(name, ".R"))
  sys.source(path, envir = environment())
}

# Four places over ten years. "mix" is 0.3 of a and 0.7 of b until year 6, and
# 5 lower afterward.
places <- local({
  year <- 1:10
  a <- 100 + 3 * year
  b <- 80 - year + 4 * sin(year)
  c <- 60 + 5 * cos(year)
  mix <- 0.3 * a + 0.7 * b - 5 * (year > 6)
  outcomes <- rbind(a = a, b = b, c = c, mix = mix)
  colnames(outcomes) <- year
  outcomes
})

testthat::test_that("the weights of a known mixture are recovered", {
  weights <- synthetic_weights(places, "mix", last = 6)
  testthat::expect_equal(weights, c(a = 0.3, b = 0.7, c = 0), tolerance = 1e-3)
})

testthat::test_that("the weights are a weighted average for every place", {
  for (place in rownames(places)) {
    weights <- synthetic_weights(places, place, last = 6)
    testthat::expect_equal(sum(weights), 1)
    testthat::expect_true(all(weights >= 0))
    testthat::expect_false(place %in% names(weights))
  }
})

testthat::test_that("a place above all others gets the highest one", {
  # a is above b, c and mix in every year, and mix is the highest of those.
  weights <- synthetic_weights(places, "a", last = 6)
  testthat::expect_equal(weights[["mix"]], 1, tolerance = 1e-6)
})

testthat::test_that("the last year is matched and later years are not", {
  # The target equals a until year 5 and b in year 6, where they are far apart.
  target <- c(places["a", 1:5], places["b", 6:10])
  outcomes <- rbind(places[c("a", "b"), ], target = target)
  before <- synthetic_weights(outcomes, "target", last = 5)
  testthat::expect_equal(before[["a"]], 1, tolerance = 1e-6)
  with_last <- synthetic_weights(outcomes, "target", last = 6)
  testthat::expect_lt(with_last[["a"]], 0.99)
})

testthat::test_that("more places than years still give an exact match", {
  outcomes <- withr::with_seed(1, matrix(stats::runif(20 * 5, 50, 150), 20))
  dimnames(outcomes) <- list(paste0("place", 1:20), 1:5)
  target <- colMeans(outcomes[1:3, ])
  gap <- gap_by_year(rbind(outcomes, target = target), "target", last = 5)
  testthat::expect_equal(unname(gap), rep(0, 5), tolerance = 0.01)
})

testthat::test_that("the gap is the known change", {
  gap <- gap_by_year(places, "mix", last = 6)
  testthat::expect_equal(unname(gap), rep(c(0, -5), c(6, 4)), tolerance = 0.01)
})

testthat::test_that("the ratio divides the later gaps by the earlier ones", {
  gap <- c(`1` = 1, `2` = -1, `3` = 2, `4` = 4)
  testthat::expect_equal(gap_ratio(gap, last = 2), (4 + 16) / 2)
})

testthat::test_that("a single other place gets all the weight", {
  pair <- places[c("a", "mix"), ]
  testthat::expect_equal(synthetic_weights(pair, "mix", last = 6), c(a = 1))
  testthat::expect_equal(
    gap_by_year(pair, "mix", last = 6), pair["mix", ] - pair["a", ]
  )
})

# The lines on the open plot, in the order drawn: one list of `y` and `width`
# per line, read from the calls that the graphics device recorded.
drawn_lines <- function() {
  calls <- lapply(grDevices::recordPlot()[[1]], function(call) call[[2]])
  calls <- Filter(function(call) call[[1]]$name == "C_plotXY", calls)
  lapply(calls, function(call) {
    list(y = unname(call[[2]]$y), width = call[[9]])
  })
}

# Open a plot that is never shown, and keep the calls that draw on it.
open_plot <- function() {
  grDevices::pdf(NULL)
  grDevices::dev.control(displaylist = "enable")
}

# The ends of the axes, without the 4% that base graphics adds at each end.
axis_ends <- function() {
  ends <- graphics::par("usr") # nolint: undesirable_function_linter.
  size <- c(ends[2] - ends[1], ends[4] - ends[3]) * 0.04 / 1.08
  ends + c(size[1], -size[1], size[2], -size[2])
}

testthat::test_that("the outcome plot draws the place and its comparison", {
  open_plot()
  on.exit(grDevices::dev.off())
  plot_by_place(places["a", ], places["b", ], "Packs", c("a", "b"), start = 7)
  y <- lapply(drawn_lines(), function(line) line$y)
  testthat::expect_equal(
    y, list(unname(places["a", ]), unname(places["b", ]))
  )
  testthat::expect_equal(
    axis_ends(), c(1, 10, 0, max(places[c("a", "b"), ]))
  )
})

testthat::test_that("the gap plot draws every place and marks the chosen one", {
  open_plot()
  on.exit(grDevices::dev.off())
  gaps <- sweep(places, 2, places["b", ])
  plot_gaps(gaps, "a", ylim = c(-50, 60), start = 7)
  lines <- drawn_lines()
  y <- lapply(lines, function(line) line$y)
  testthat::expect_equal(
    y, lapply(c(rownames(gaps), "a"), function(name) unname(gaps[name, ]))
  )
  width <- vapply(lines, function(line) line$width, numeric(1))
  testthat::expect_equal(which(width == max(width)), nrow(gaps) + 1)
  testthat::expect_equal(axis_ends(), c(1, 10, -50, 60))
})
