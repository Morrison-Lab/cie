# One row per person per month at risk, for pooled logistic hazard models.
expand_person_months <- function(dat) {
  rows <- rep(seq_len(nrow(dat)), dat$time)
  pm <- dat[rows, ]
  pm$month <- sequence(dat$time)
  last <- pm$month == pm$time
  pm$y_out <- as.integer(last & pm$event == 1L)
  pm$y_comp <- as.integer(last & pm$event == 2L)
  rownames(pm) <- NULL
  return(pm)
}
