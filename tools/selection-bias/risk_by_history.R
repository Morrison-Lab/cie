# True ten-year risks of breast-cancer death by family history.
#
# Returns one row per level of family history in `dat`: the number of women,
# and their mean risk under each strategy, computed from the hazards in
# `params` that generated the data.
# nolint start: object_usage_linter.
risk_by_history <- function(dat, params) {
  true_risks <- function(group) {
    risks <- data.frame(
      fh = group$fh[1],
      women = nrow(group),
      biennial = true_screening_risk(group, strategy = 0, params = params),
      annual = true_screening_risk(group, strategy = 1, params = params)
    )
    return(risks)
  }
  risks <- split(dat, dat$fh) |>
    lapply(FUN = true_risks) |>
    dplyr::bind_rows()
  return(risks)
}
# nolint end
