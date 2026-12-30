# A cohort in which women choose whether to be screened, and screening changes
# nobody's age at death.
#
# Half of the women are health-conscious. They are more likely to choose
# screening, and their hazard of death from causes other than breast cancer is
# half that of the other women. Adds the columns `health_conscious` and
# `screened` (both 0 or 1) to the output of apply_screening(). `screened`
# women are screened at `screen_ages`.

# The other functions are defined in the sibling files of
# tools/natural-history/, which the chapter sources together.
# nolint start: object_usage_linter.
simulate_screening_choice <- function(n, screen_ages, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  groups <- list()
  for (health_conscious in c(0, 1)) {
    params <- default_natural_history_params()
    params$other_rate <- if (health_conscious == 1) 0.002 else 0.004
    women <- simulate_natural_history(n / 2, params)
    choice <- if (health_conscious == 1) 0.7 else 0.3
    screened <- stats::rbinom(nrow(women), 1, choice)
    for (value in c(0, 1)) {
      ages <- if (value == 1) screen_ages else numeric(0)
      group <- apply_screening(women[screened == value, ], ages, params)
      group$health_conscious <- health_conscious
      group$screened <- value
      groups[[length(groups) + 1]] <- group
    }
  }
  result <- do.call(rbind, groups)
  result$id <- seq_len(nrow(result))
  rownames(result) <- NULL
  return(result)
}
# nolint end
