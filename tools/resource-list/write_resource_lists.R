# Writes the resource lists on the home page from resources.csv:
# one section per `section`, one bullet per row.
# The `kind` column (book, course, ...) is not printed.
# It is kept so that the list can be filtered or sorted later.
# The tests are in tools/tests/test-resource-list.R.
#
# Returns every section as Markdown that knitr prints as is.
# format_section() is in format_section.R, which is sourced with this file.
# nolint start: object_usage_linter.
write_resource_lists <- function(path = "resources.csv") {
  resources <- utils::read.csv(path, na.strings = "", encoding = "UTF-8")
  section <- factor(resources$section, levels = unique(resources$section))
  sections <- split(resources, section)
  lines <- lapply(sections, format_section)
  markdown <- paste(unlist(lines), collapse = "\n")
  knitr::asis_output(enc2utf8(markdown))
}
# nolint end
