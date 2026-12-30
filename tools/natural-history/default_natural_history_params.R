# Parameters of the simulated natural history of breast cancer.
#
# The onset rates, the mean sojourn time, the nonprogressive share, and the
# sensitivity are the estimates in Table 2 of Ryser et al. (2022),
# doi:10.7326/M21-3577. The other values are chosen for illustration:
# `survival_ratio` makes survival after clinical diagnosis proportional to the
# sojourn time, `other_rate` and `other_growth` give a hazard of death from
# other causes that doubles about every eight years of age, and
# `survival_gain` multiplies the survival of a cancer that a screen finds
# (1 means that screening does not change when anyone dies).
default_natural_history_params <- function(survival_gain = 1) {
  params <- list(
    onset_ages = c(40, 55, 65),
    onset_rates = c(0.0017, 0.0029, 0.0035),
    mean_sojourn = 6.6,
    nonprogressive = 0.045,
    sensitivity = 0.814,
    survival_ratio = 6,
    other_rate = 0.003,
    other_growth = 0.09,
    survival_gain = survival_gain
  )
  return(params)
}
