# Makes tools/interrupted-time-series/breast_cancer_by_year.csv, which the
# interrupted time series chapter reads, from the U.S. Cancer Statistics data
# tables of the Centers for Disease Control and Prevention (1999-2023). The
# download is 36 MB, so the repository holds only the counts that the chapter
# uses.
#
# Run from the repository root:
# Rscript tools/interrupted-time-series/prepare_breast_cancer_by_year.R

source_url <- paste0(
  "https://www.cdc.gov/cancer/uscs/USCS-1999-2023-ASCII.zip"
)
folder <- tempfile("uscs")
dir.create(folder)
options(timeout = 1800) # nolint: undesirable_function_linter.
utils::download.file(source_url, file.path(folder, "uscs.zip"), mode = "wb")
utils::unzip(
  file.path(folder, "uscs.zip"),
  files = "BYAGE.TXT", exdir = folder
)
by_age <- utils::read.delim(file.path(folder, "BYAGE.TXT"), sep = "|")

# New cases of invasive breast cancer in women. In situ cancers have a site
# name of their own.
chosen <- by_age$EVENT_TYPE == "Incidence" & by_age$RACE == "All Races" &
  by_age$SEX == "Female" & by_age$SITE == "Female Breast" &
  # Other rows hold several years together, such as 2019-2023.
  grepl("^[0-9]{4}$", by_age$YEAR)
five_year_groups <- paste(seq(40, 75, 5), seq(44, 79, 5), sep = "-")
women <- by_age[chosen & by_age$AGE %in% five_year_groups, ]
by_year <- data.frame(
  year = as.integer(women$YEAR),
  ages = women$AGE,
  cases = as.integer(women$COUNT),
  population = as.integer(women$POPULATION)
)
by_year <- by_year[order(by_year$year, by_year$ages), ]
# The chapter stops at 2008, before the advice on mammograms changed.
by_year <- by_year[by_year$year <= 2008, ]
utils::write.csv(
  by_year, "tools/interrupted-time-series/breast_cancer_by_year.csv",
  row.names = FALSE
)
