# The estimated probability of a screen in each row of the monthly cohort.
#
# A logistic regression on the months since the last screen, as a category, on
# the last result and on family history. Months past 27 share one category.
# Women with the same values are counted together, so the fit is quick.
#
# count: how many times each row counts, which a bootstrap uses.
fit_screen_probability <- function(dat, count = rep(1, nrow(dat))) {
  since <- pmin(dat$since, 28)
  cell <- 4 * since + 2 * dat$abnormal + dat$fh
  totals <- rowsum(cbind(screened = count * dat$screened, n = count), cell)
  totals <- totals[totals[, "n"] > 0, ]
  cells <- as.integer(rownames(totals))
  groups <- data.frame(
    screened = totals[, "screened"],
    not_screened = totals[, "n"] - totals[, "screened"],
    since = factor(cells %/% 4),
    abnormal = cells %/% 2 %% 2,
    fh = cells %% 2
  )
  fit <- stats::glm(
    cbind(screened, not_screened) ~ since + abnormal + fh,
    family = stats::binomial, data = groups
  )
  p_screen <- unname(stats::fitted(fit))[match(cell, cells)]
  return(p_screen)
}
