# Mean squared gap after the year `last`, divided by the mean squared gap up to
# and including it. `gap` is a vector named by year.
gap_ratio <- function(gap, last) {
  early <- as.numeric(names(gap)) <= last
  mean(gap[!early]^2) / mean(gap[early]^2)
}
