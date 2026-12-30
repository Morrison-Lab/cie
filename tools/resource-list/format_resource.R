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
