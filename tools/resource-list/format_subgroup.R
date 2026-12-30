# Returns the lines of one subgroup: its name, if any, then its bullets.
# format_resource() is in format_resource.R, which is sourced with this file.
# nolint start: object_usage_linter.
format_subgroup <- function(resources) {
  rows <- split(resources, seq_len(nrow(resources)))
  bullets <- vapply(rows, format_resource, character(1))
  heading <- character(0)
  if (!is.na(resources$subgroup[1])) {
    heading <- paste0(resources$subgroup[1], ":\n")
  }
  c(heading, bullets, "")
}
# nolint end
