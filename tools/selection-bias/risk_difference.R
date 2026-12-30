# Risk of breast-cancer death under annual minus biennial screening.
#
# `dat` holds one row per woman, with her strategy in `annual` (1 annual,
# 0 biennial) and her outcome in `died` (1 or 0). `weight` counts each woman
# as that many women; the default counts each once.
risk_difference <- function(dat, weight = rep(1, nrow(dat))) {
  stopifnot(length(weight) == nrow(dat), !anyNA(dat$died))
  risk_under <- function(strategy) {
    followed <- dat$annual == strategy
    risk <- stats::weighted.mean(dat$died[followed], w = weight[followed])
    return(risk)
  }
  difference <- risk_under(1) - risk_under(0)
  return(difference)
}
