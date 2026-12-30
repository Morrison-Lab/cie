# Coefficients of the simulated cohort whose women choose a screening interval
# again in every round. Each one is a log odds ratio, except the `_int` ones,
# which are log odds.
default_rounds_params <- function() {
  params <- list(
    # Baseline: family history, and an unmeasured tendency to develop tumors.
    p_fh = 0.15, p_u = 0.3,
    # An abnormal result. More screens in the last round give more chances.
    abn_int = -2.2, abn_annual = 1.2, abn_u = 1.8,
    # The choice of annual screening for the next round.
    ann_int = -1.3, ann_abnormal = 1.6, ann_previous = 1.6,
    ann_fh = 0.7, ann_age = 0.3,
    # Death from breast cancer by year 10, per round of annual screening.
    death_int = -3.2, death_annual = -0.3, death_u = 2,
    death_fh = 0.7, death_age = 0.4
  )
  return(params)
}
