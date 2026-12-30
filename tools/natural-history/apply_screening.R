# What would happen to each simulated woman if she were screened at
# `screen_ages`, with `numeric(0)` for no screening.
#
# Adds these columns to the output of simulate_natural_history():
# - `screen_age`: age at the screen that finds a cancer (`Inf` if none does);
# - `diagnosis`: age at diagnosis, by a screen or by symptoms (`Inf` if she
#   dies first or never has a cancer);
# - `route`: "screen", "clinical" or "none";
# - `death`: age at death, and `cause`: "breast cancer" or "other".
# It also changes `cancer_death`, the age at which the cancer would kill, for
# the women whom early detection helps.
apply_screening <- function(women, screen_ages, params, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  screen_age <- rep(Inf, nrow(women))
  for (age in screen_ages) {
    detectable <- is.infinite(screen_age) & women$onset <= age &
      women$clinical > age & women$other_death > age
    found <- detectable & stats::runif(nrow(women)) < params$sensitivity
    screen_age[found] <- age
  }
  by_screen <- is.finite(screen_age)
  cancer_death <- women$cancer_death
  gained <- by_screen & is.finite(women$clinical)
  cancer_death[gained] <- women$clinical[gained] + params$survival_gain *
    (women$cancer_death[gained] - women$clinical[gained])
  by_symptoms <- !by_screen & women$clinical < women$other_death

  result <- women
  result$screen_age <- screen_age
  result$diagnosis <- ifelse(
    by_screen, screen_age, ifelse(by_symptoms, women$clinical, Inf)
  )
  result$route <- ifelse(
    by_screen, "screen", ifelse(by_symptoms, "clinical", "none")
  )
  result$cancer_death <- cancer_death
  result$death <- pmin(cancer_death, women$other_death)
  result$cause <- ifelse(
    cancer_death < women$other_death, "breast cancer", "other"
  )
  return(result)
}
