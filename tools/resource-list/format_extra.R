# Returns a nested bullet of extra links, or "" when the row has none.
format_extra <- function(label, urls) {
  if (is.na(label) || is.na(urls)) {
    return("")
  }
  url_list <- strsplit(urls, " ", fixed = TRUE)[[1]]
  links <- paste0("<", url_list, ">", collapse = ", ")
  paste0("\n  - ", label, ": ", links)
}
