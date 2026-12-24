# E-value of an observed risk ratio (VanderWeele and Ding 2017).
# A risk ratio below 1 is replaced by its reciprocal first.
e_value <- function(rr) {
  stopifnot(rr > 0)
  rr_above_one <- pmax(rr, 1 / rr)
  result <- rr_above_one + sqrt(rr_above_one * (rr_above_one - 1))
  return(result)
}
