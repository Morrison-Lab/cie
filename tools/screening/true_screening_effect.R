# Exact effect of annual screening, compared with biennial screening, on the
# 10-year risk of breast-cancer death, averaged over the women in `dat`,
# in percentage points.
# nolint start: object_usage_linter.
true_screening_effect <- function(dat, params) {
  # true_screening_risk() is defined in tools/screening/true_screening_risk.R.
  annual <- true_screening_risk(dat, 1, params)
  biennial <- true_screening_risk(dat, 0, params)
  effect <- 100 * (annual - biennial)
  return(effect)
}
# nolint end
