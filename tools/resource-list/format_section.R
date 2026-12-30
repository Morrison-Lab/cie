# Returns the lines of one section: its heading, then its subgroups.
# format_subgroup() is in format_subgroup.R, which is sourced with this file.
# nolint start: object_usage_linter.
format_section <- function(resources) {
  subgroup <- resources$subgroup
  subgroup[is.na(subgroup)] <- ""
  groups <- split(resources, factor(subgroup, levels = unique(subgroup)))
  lines <- lapply(groups, format_subgroup)
  c(paste0("## ", resources$section[1], "\n"), unlist(lines))
}
# nolint end
