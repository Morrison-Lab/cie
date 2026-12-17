# Risks under each screening strategy from pooled logistic models for the
# two cause-specific hazards, standardized over the measured covariates
# (the parametric g-formula). Used by the chapters on competing events and
# negative controls.

fit_cause_specific_hazards <- function(person_months) {
  formula_out <- y_out ~ annual * splines::ns(month, df = 4) + fh + age
  fit_out <- stats::glm(formula_out, family = stats::binomial,
                        data = person_months)
  fit_comp <- stats::glm(stats::update(formula_out, y_comp ~ .),
                         family = stats::binomial, data = person_months)
  result <- list(out = fit_out, comp = fit_comp)
  return(result)
}
