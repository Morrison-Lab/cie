# A simulated cohort in which a woman can be screened in any month.
#
# Every number it produces is simulated. Each woman has an index screen at
# month 0. In each later month she may be screened again, which depends on the
# months since her last screen, its result and her family history. Then she may
# die of breast cancer, which is more likely the longer ago her last screen was.
#
# Returns one row per woman and month until her death or the end of follow-up:
#   since     months since her last screen, before this month's decision
#   abnormal  the result of that last screen
#   screened  1 if she is screened this month
#   died      1 if she dies of breast cancer this month
# The column `u` is a tendency to develop tumors that an analyst would not
# have measured.

# default_schedule_params() and schedule_probabilities() are defined in sibling
# files, which the chapters source together.
# nolint start: object_usage_linter.
simulate_screening_months <- function(n, params = default_schedule_params(),
                                      seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  prob <- schedule_probabilities(params)
  women <- data.frame(
    id = seq_len(n),
    fh = stats::rbinom(n, 1, params$p_fh),
    u = stats::rbinom(n, 1, params$p_u)
  )
  women$since <- 1
  women$abnormal <- stats::rbinom(n, 1, prob$abnormal(women$u))
  months <- vector("list", params$horizon)
  for (month in seq_len(params$horizon)) {
    n_alive <- nrow(women)
    now <- women
    now$month <- rep(month, n_alive)
    now$screened <- stats::rbinom(
      n_alive, 1, prob$screen(now$since, now$abnormal, now$fh)
    )
    result <- stats::rbinom(n_alive, 1, prob$abnormal(now$u))
    since_after <- ifelse(now$screened == 1, 0, now$since)
    now$died <- stats::rbinom(
      n_alive, 1, prob$death(since_after, now$u, now$fh)
    )
    months[[month]] <- now
    women$since <- since_after + 1
    women$abnormal <- ifelse(now$screened == 1, result, women$abnormal)
    women <- women[now$died == 0, ]
  }
  dat <- do.call(rbind, months)
  dat <- dat[order(dat$id, dat$month), ]
  rownames(dat) <- NULL
  return(dat)
}
# nolint end
