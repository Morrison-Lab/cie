# Writes the resource lists on the home page from resources.csv:
# one section per `section`, one bullet per row.
# The `kind` column (book, course, ...) is not printed.
# It is kept so that the list can be filtered or sorted later.
# The tests are in tools/tests/test-resource_list.R.

# Returns a nested bullet of extra links, or "" when the row has none.
format_extra <- function(label, urls) {
  if (is.na(label) || is.na(urls)) {
    return("")
  }
  url_list <- strsplit(urls, " ", fixed = TRUE)[[1]]
  links <- paste0("<", url_list, ">", collapse = ", ")
  paste0("\n  - ", label, ": ", links)
}

# Returns the bullet for one row: a citation if it has a citekey, else a link.
format_resource <- function(resource) {
  if (!is.na(resource$citekey)) {
    cited <- paste0("- @", resource$citekey)
    if (!is.na(resource$description)) {
      cited <- paste0(cited, ": ", resource$description)
    }
    return(cited)
  }
  link <- paste0("<", resource$url, ">")
  if (!is.na(resource$title)) {
    link <- paste0("[", resource$title, "](", resource$url, ")")
  }
  if (!is.na(resource$authors)) {
    link <- paste0(link, ", by ", resource$authors)
  }
  blurb <- ""
  if (!is.na(resource$description)) {
    blurb <- paste0(": ", resource$description)
  }
  extra <- format_extra(resource$extra_label, resource$extra_urls)
  paste0("- ", link, blurb, extra)
}

# Returns the lines of one subgroup: its name, if any, then its bullets.
format_subgroup <- function(resources) {
  rows <- split(resources, seq_len(nrow(resources)))
  bullets <- vapply(rows, format_resource, character(1))
  heading <- character(0)
  if (!is.na(resources$subgroup[1])) {
    heading <- paste0(resources$subgroup[1], ":\n")
  }
  c(heading, bullets, "")
}

# Returns the lines of one section: its heading, then its subgroups.
format_section <- function(resources) {
  subgroup <- resources$subgroup
  subgroup[is.na(subgroup)] <- ""
  groups <- split(resources, factor(subgroup, levels = unique(subgroup)))
  lines <- lapply(groups, format_subgroup)
  c(paste0("## ", resources$section[1], "\n"), unlist(lines))
}

# Returns every section as Markdown that knitr prints as is.
write_resource_lists <- function(path = "resources.csv") {
  resources <- utils::read.csv(path, na.strings = "", encoding = "UTF-8")
  section <- factor(resources$section, levels = unique(resources$section))
  sections <- split(resources, section)
  lines <- lapply(sections, format_section)
  markdown <- paste(unlist(lines), collapse = "\n")
  knitr::asis_output(enc2utf8(markdown))
}
