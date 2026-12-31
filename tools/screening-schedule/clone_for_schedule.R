# One clone per woman, followed until she stops following a schedule.
#
# dat: one row per woman and month, as simulate_screening_months() returns
#   it.
# window: the first and last month, counted from the last screen, in which
#   the schedule allows the next one.
#
# A clone is censored in the month of a screen before the window opens, or
# in the window's last month if there has been no screen. Returns the rows
# up to and including that month, with `censored` equal to 1 in it.
clone_for_schedule <- function(dat, window) {
  too_early <- dat$screened == 1 & dat$since < window[1]
  too_late <- dat$screened == 0 & dat$since >= window[2]
  dat$censored <- as.integer(too_early | too_late)
  n_left <- stats::ave(dat$censored, dat$id, FUN = cumsum)
  clones <- dat[n_left - dat$censored == 0, ]
  return(clones)
}
