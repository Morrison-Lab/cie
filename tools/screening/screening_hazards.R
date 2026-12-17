screening_hazards <- function(dat, strategy, months, params) {
  annual <- if (is.null(strategy)) dat$annual else rep(strategy, nrow(dat))
  age_c <- (dat$age - 55) / 10
  base_out <- params$out_int + params$out_fh * dat$fh +
    params$out_age * age_c + params$out_annual * annual +
    params$out_u * dat$u
  base_comp <- params$comp_int + params$comp_age * age_c +
    params$comp_u * dat$u
  month_term <- params$out_month * log1p(months)
  h_out <- stats::plogis(outer(base_out, month_term, `+`))
  h_comp <- stats::plogis(outer(base_comp, rep(0, length(months)), `+`))
  result <- list(h_out = h_out, h_comp = h_comp)
  return(result)
}
