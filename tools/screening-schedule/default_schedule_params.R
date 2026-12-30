# Coefficients of the simulated cohort whose women can be screened in any month.
# Each one is a log odds ratio, except the `_int` ones and `screen_base`,
# which are log odds, and `horizon`, which is a number of months.
default_schedule_params <- function() {
  # Odds of a screen, by months since the last one. Visits cluster around one
  # year and two years, with a reminder letter in months 15 and 27.
  odds_by_month <- c(
    rep(0.005, 8), rep(0.05, 6), 0.3, rep(0.01, 5), rep(0.1, 6), 0.6, 0.1
  )
  params <- list(
    horizon = 48,
    # Family history, and an unmeasured tendency to develop tumors.
    p_fh = 0.15, p_u = 0.3,
    # The result of a screen.
    abn_int = -2.2, abn_u = 2,
    # Whether a woman is screened in a given month.
    screen_base = log(odds_by_month), screen_abnormal = 1, screen_fh = 0.4,
    # Death from breast cancer in a given month, per year since the last screen.
    death_int = -8.2, death_since = 1.2, death_u = 2, death_fh = 0.7
  )
  return(params)
}
