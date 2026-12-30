# Ages at which a cancer first becomes detectable, from a rate that is constant
# between the ages in `params$onset_ages` and zero before the first of them.
# The last rate applies up to `max_age`; `Inf` means no cancer by then.
simulate_onset_age <- function(n, params, max_age = 110) {
  cuts <- c(params$onset_ages, max_age)
  onset <- rep(Inf, n)
  for (k in seq_along(params$onset_rates)) {
    waiting <- stats::rexp(n, rate = params$onset_rates[k])
    in_band <- is.infinite(onset) & cuts[k] + waiting < cuts[k + 1]
    onset[in_band] <- cuts[k] + waiting[in_band]
  }
  return(onset)
}
