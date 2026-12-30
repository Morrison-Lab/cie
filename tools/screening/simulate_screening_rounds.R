# A simulated screening cohort in which women change their screening interval.
#
# Every number it produces is simulated. Follow-up has three two-year rounds,
# which start at years 0, 2 and 4. At the start of round k, a woman's last
# result is known (`abnormal_k`), and she then chooses her interval for that
# round (`annual_k`: 1 for annual, 0 for biennial). An abnormal result makes
# annual screening more likely, and annual screening makes a later abnormal
# result more likely. `death` is death from breast cancer by year 10.
#
# The column `u` is a tendency to develop tumors. It raises the chance of an
# abnormal result and of death, and an analyst would not have measured it.
#
# With a `strategy`, every woman follows it, instead of choosing. A strategy is
# a function of the round and the last result that returns 1 or 0.

# default_rounds_params() and rounds_probabilities() are defined in the
# sibling files of tools/screening/, which the chapters source together.
# nolint start: object_usage_linter.
simulate_screening_rounds <- function(n, params = default_rounds_params(),
                                      strategy = NULL, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  prob <- rounds_probabilities(params)
  dat <- data.frame(
    id = seq_len(n),
    fh = stats::rbinom(n, 1, params$p_fh),
    age = stats::runif(n, 40, 74),
    u = stats::rbinom(n, 1, params$p_u)
  )
  previous <- rep(0, n)
  n_annual <- rep(0, n)
  for (k in 0:2) {
    abnormal <- stats::rbinom(n, 1, prob$abnormal(dat, previous))
    chosen <- stats::rbinom(n, 1, prob$annual(dat, abnormal, previous))
    annual <- if (is.null(strategy)) chosen else strategy(k, abnormal)
    dat[[paste0("abnormal_", k)]] <- abnormal
    dat[[paste0("annual_", k)]] <- annual
    previous <- annual
    n_annual <- n_annual + annual
  }
  dat$death <- stats::rbinom(n, 1, prob$death(dat, n_annual))
  return(dat)
}
# nolint end
