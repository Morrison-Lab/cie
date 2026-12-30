# Tests for the functions in tools/resource-list/,
# which write the resource lists of the home page.
# Run from the repository root:
# Rscript -e 'testthat::test_dir("tools/tests", stop_on_warning = TRUE)'

folder <- testthat::test_path("..", "resource-list")
for (f in list.files(folder, full.names = TRUE)) {
  sys.source(f, envir = environment())
}

# Three rows, one for each kind of bullet: a plain link, a link with authors
# and extra links, and a citation with a description.
resource_rows <- c(
  paste0(
    "section,subgroup,kind,title,authors,url,description,",
    "extra_label,extra_urls,citekey"
  ),
  "Courses,,course,Course A,,https://a.example,,,,",
  paste0(
    "Books,Free online,book,Book B,Jos\u00e9 Nu\u00f1ez,https://b.example,,",
    "Code,https://b.example/r https://b.example/py,"
  ),
  "Books,To cite,book,,,,The standard text,,,hernan2020causal"
)

write_csv_file <- function(rows, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(enc2utf8(rows), path, useBytes = TRUE)
  path
}

expected_markdown <- paste(
  c(
    "## Courses",
    "",
    "- [Course A](https://a.example)",
    "",
    "## Books",
    "",
    "Free online:",
    "",
    "- [Book B](https://b.example), by Jos\u00e9 Nu\u00f1ez",
    "  - Code: <https://b.example/r>, <https://b.example/py>",
    "",
    "To cite:",
    "",
    "- @hernan2020causal: The standard text",
    ""
  ),
  collapse = "\n"
)

testthat::test_that("each kind of row becomes its own bullet", {
  path <- write_csv_file(resource_rows)
  markdown <- as.character(write_resource_lists(path))
  testthat::expect_identical(markdown, expected_markdown)
})

testthat::test_that("an accented name does not end the lists in a C locale", {
  path <- write_csv_file(resource_rows)
  withr::local_locale(LC_CTYPE = "C")
  markdown <- as.character(write_resource_lists(path))
  testthat::expect_identical(Encoding(markdown), "UTF-8")
  testthat::expect_identical(charToRaw(markdown), charToRaw(expected_markdown))
})

testthat::test_that("knitr shows the lists as Markdown", {
  path <- write_csv_file(resource_rows)
  testthat::expect_s3_class(write_resource_lists(path), "knit_asis")
})

testthat::test_that("a resource without a title shows its address", {
  rows <- c(resource_rows[1], "Courses,,website,,,https://c.example,Notes,,,")
  markdown <- as.character(write_resource_lists(write_csv_file(rows)))
  testthat::expect_match(markdown, "- <https://c.example>: Notes", fixed = TRUE)
})
