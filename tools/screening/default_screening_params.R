default_screening_params <- function(confounding_u = 0) {
  params <- list(
    ps_int = -0.6, ps_fh = 2.0, ps_age = 0.5, ps_u = confounding_u,
    out_int = -7.6, out_fh = 1.2, out_age = 0.5, out_annual = -0.35,
    out_u = -0.6,
    out_month = 0.15,
    comp_int = -6.2, comp_age = 0.9, comp_u = -0.8
  )
  return(params)
}
