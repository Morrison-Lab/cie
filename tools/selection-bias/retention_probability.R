# Probability that a trial still knows a woman's outcome at ten years, by the
# strategy she was assigned (`annual`, 1 or 0) and her family history (`fh`,
# 1 or 0). The strategy and the family history act together: most losses are
# women whose strategy does not suit their risk.
# nolint start: object_usage_linter.
retention_probability <- function(annual, fh) {
  suited <- annual == fh
  probability <- dplyr::case_when(
    suited ~ 0.9,
    annual == 1 ~ 0.5,
    .default = 0.4
  )
  return(probability)
}
# nolint end
