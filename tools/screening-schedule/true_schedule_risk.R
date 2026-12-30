# The exact risk of breast-cancer death by each month if every woman followed a
# schedule: a next screen between months `window[1]` and `window[2]` after the
# last one. Inside the window, a woman is screened with the same probability as
# in the cohort, and in its last month she is screened if she has not been yet.
#
# It adds up the probability of every state a woman can be in: her covariates,
# the months since her last screen, and its result.

# default_schedule_params() and schedule_probabilities() are defined in the
# sibling files of tools/screening-schedule/.
# nolint start: object_usage_linter.
true_schedule_risk <- function(window, params = default_schedule_params()) {
  prob <- schedule_probabilities(params)
  states <- expand.grid(
    since = seq_len(window[2]), abnormal = 0:1, fh = 0:1, u = 0:1
  )
  p_abnormal <- prob$abnormal(states$u)
  p_result <- ifelse(states$abnormal == 1, p_abnormal, 1 - p_abnormal)
  p_baseline <- stats::dbinom(states$fh, 1, params$p_fh) *
    stats::dbinom(states$u, 1, params$p_u)
  p_screen <- prob$screen(states$since, states$abnormal, states$fh)
  p_screen[states$since < window[1]] <- 0
  p_screen[states$since == window[2]] <- 1
  survive_screened <- 1 - prob$death(0, states$u, states$fh)
  survive_not <- 1 - prob$death(states$since, states$u, states$fh)
  person <- interaction(states$fh, states$u, drop = TRUE)

  alive <- ifelse(states$since == 1, p_baseline * p_result, 0)
  risk <- numeric(params$horizon)
  for (month in seq_len(params$horizon)) {
    screened <- alive * p_screen * survive_screened
    not_screened <- alive * (1 - p_screen) * survive_not
    # A screen starts the count again, with a new result.
    restarted <- stats::ave(screened, person, FUN = sum) * p_result
    # Without one, the count goes up by a month. The rows run over `since`
    # first, so the previous row holds the previous month.
    waited <- c(0, utils::head(not_screened, -1))
    alive <- ifelse(states$since == 1, restarted, waited)
    risk[month] <- 1 - sum(alive)
  }
  return(risk)
}
# nolint end
