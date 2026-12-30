# Share of diagnosed women who would not die of breast cancer within `years`
# years of the age `start` if nothing else could kill them first, for each
# value of `years`. `outcomes` is output of apply_screening(), restricted to
# the diagnosed women to follow, and `start` holds the age from which to count
# for each of them. The simulation knows the age at which each cancer would
# kill, so a death from another cause does not hide it.
compute_case_survival <- function(outcomes, start, years) {
  stopifnot(length(start) == nrow(outcomes), all(is.finite(start)))
  time_to_death <- outcomes$cancer_death - start
  survival <- numeric(length(years))
  for (i in seq_along(years)) {
    survival[i] <- mean(time_to_death > years[i])
  }
  return(survival)
}
