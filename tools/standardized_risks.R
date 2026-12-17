# Risks under each screening strategy from pooled logistic models for the
# two cause-specific hazards, standardized over the measured covariates
# (the parametric g-formula). Used by the chapters on competing events and
# negative controls.

fit_cause_specific_hazards <- function(person_months) {
  formula_out <- y_out ~ annual * splines::ns(month, df = 4) + fh + age
  fit_out <- stats::glm(formula_out, family = stats::binomial,
                        data = person_months)
  fit_comp <- stats::glm(stats::update(formula_out, y_comp ~ .),
                         family = stats::binomial, data = person_months)
  result <- list(out = fit_out, comp = fit_comp)
  return(result)
}

# Average, over the women in `dat`, of each woman's predicted risks by month
# `horizon` had she followed `strategy` (1 annual, 0 biennial).
standardized_risks <- function(fits, dat, strategy, horizon = 120) {
  grid <- dat[rep(seq_len(nrow(dat)), each = horizon), c("fh", "age")]
  grid$annual <- strategy
  grid$month <- rep(seq_len(horizon), nrow(dat))
  predict_matrix <- function(fit) {
    h <- stats::predict(fit, grid, type = "response")
    matrix(h, ncol = horizon, byrow = TRUE)
  }
  h_out <- predict_matrix(fits$out)
  h_comp <- predict_matrix(fits$comp)
  alive_end <- t(apply(1 - h_out - h_comp, 1, cumprod))
  alive_start <- cbind(1, alive_end[, -horizon, drop = FALSE])
  result <- data.frame(
    month = seq_len(horizon),
    total = colMeans(t(apply(h_out * alive_start, 1, cumsum))),
    competing = colMeans(t(apply(h_comp * alive_start, 1, cumsum))),
    net = colMeans(1 - t(apply(1 - h_out, 1, cumprod))),
    net_competing = colMeans(1 - t(apply(1 - h_comp, 1, cumprod)))
  )
  return(result)
}
