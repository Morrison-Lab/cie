# The weighted risk under each schedule at the end of follow-up, in
# bootstrap samples of women.
#
# dat: the monthly cohort, in order of `id` and `month`.
# windows: a named list of windows, one per schedule.
#
# Each sample draws women with replacement, and a woman's months and all
# her clones come with her. A woman who is drawn twice counts twice, which
# gives the same estimate as copying her rows. The model for screening is
# fitted again in every sample. Returns a matrix with a row per sample.

# The functions it calls are defined in the sibling files, which the
# chapters source together.
# nolint start: object_usage_linter.
bootstrap_schedule_risks <- function(dat, windows, n_boot, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  woman <- match(dat$id, unique(dat$id))
  n_women <- max(woman)
  dat$row <- seq_len(nrow(dat))
  clones <- lapply(windows, clone_for_schedule, dat = dat)
  one_sample <- function(b) {
    drawn <- sample.int(n_women, n_women, replace = TRUE)
    count <- tabulate(drawn, n_women)[woman]
    p_screen <- fit_screen_probability(dat, count)
    risks <- Map(
      function(schedule_clones, window) {
        kept <- schedule_clones[count[schedule_clones$row] > 0, ]
        kept$p_screen <- p_screen[kept$row]
        weight <- censoring_weights(kept, window) * count[kept$row]
        utils::tail(clone_risk_curve(kept, weight)$risk, 1)
      },
      clones, windows
    )
    return(unlist(risks))
  }
  risks <- t(vapply(seq_len(n_boot), one_sample, numeric(length(windows))))
  return(risks)
}
# nolint end
