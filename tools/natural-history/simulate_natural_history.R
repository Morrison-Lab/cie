# Simulate the natural history of breast cancer in women who reach age 50
# alive and without a clinical diagnosis.
#
# Every number it produces is simulated. Ages are in years. The columns are
# what would happen to each woman with no screening at all:
# - `other_death`: age at death from a cause other than breast cancer;
# - `onset`: age when a screen could first find a cancer (`Inf` if never);
# - `clinical`: age when symptoms would lead to a diagnosis (`Inf` if never);
# - `cancer_death`: age at death from breast cancer if nothing else killed her
#   first (`Inf` if never).

# simulate_onset_age() is defined in the sibling file of
# tools/natural-history/, which the chapter sources together.
# nolint start: object_usage_linter.
simulate_natural_history <- function(n, params, start_age = 50, seed = NULL) {
  stopifnot(n >= 1, params$mean_sojourn > 0, params$survival_ratio > 0)
  if (!is.null(seed)) set.seed(seed)
  # Gompertz ages at death from other causes, given survival to `start_age`.
  death_draw <- stats::rexp(n) * params$other_growth / params$other_rate
  other_death <- start_age + log1p(death_draw) / params$other_growth
  onset <- simulate_onset_age(n, params)
  sojourn <- stats::rexp(n, rate = 1 / params$mean_sojourn)
  sojourn[stats::runif(n) < params$nonprogressive] <- Inf
  clinical <- onset + sojourn
  cancer_death <- clinical +
    sojourn * params$survival_ratio * stats::rexp(n)
  women <- data.frame(
    other_death = other_death,
    onset = onset,
    sojourn = ifelse(is.finite(onset), sojourn, NA),
    clinical = clinical,
    cancer_death = cancer_death
  )
  eligible <- women$clinical > start_age
  result <- women[eligible, ]
  result$id <- seq_len(nrow(result))
  rownames(result) <- NULL
  return(result)
}
# nolint end
