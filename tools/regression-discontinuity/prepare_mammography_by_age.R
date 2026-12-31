# Makes tools/regression-discontinuity/mammography_by_age.csv, which the
# regression discontinuity chapter reads, from the 2022 Behavioral Risk Factor
# Surveillance System (BRFSS) of the Centers for Disease Control and
# Prevention. The survey file is in the public domain and is 1.1 GB unpacked,
# so the repository holds only the summary by single year of age.
#
# Run from the repository root, with the haven package installed:
# Rscript tools/regression-discontinuity/prepare_mammography_by_age.R

source_url <- paste0(
  "https://www.cdc.gov/brfss/annual_data/2022/files/LLCP2022XPT.zip"
)
folder <- tempfile("brfss")
dir.create(folder)
options(timeout = 1800) # nolint: undesirable_function_linter.
utils::download.file(source_url, file.path(folder, "brfss.zip"), mode = "wb")
utils::unzip(file.path(folder, "brfss.zip"), exdir = folder)
# The name of the unpacked file ends in a space.
survey_file <- list.files(folder, pattern = "XPT", full.names = TRUE)

brfss <- haven::read_xpt(
  survey_file,
  col_select = c(
    "_AGE80", "_AGEG5YR", "SEXVAR", "HADMAM", "HOWLONG", "_HLTHPLN",
    "_LLCPWT", "_STSTR"
  )
)
answers <- data.frame(
  # _AGE80 holds a value that the survey filled in when a person gave no age,
  # which _AGEG5YR marks with 14. Those people are left out.
  age = ifelse(brfss[["_AGEG5YR"]] %in% 14, NA, brfss[["_AGE80"]]),
  female = brfss[["SEXVAR"]] == 2,
  # HADMAM: ever had a mammogram (1 yes, 2 no; 7, 9 and blank have no answer).
  # HOWLONG: time since the last one (1 is within the past year; 7 and 9 have
  # no answer).
  past_year = ifelse(
    brfss[["HADMAM"]] %in% 2, 0,
    ifelse(
      brfss[["HADMAM"]] %in% 1 & brfss[["HOWLONG"]] %in% 1:5,
      as.numeric(brfss[["HOWLONG"]] %in% 1), NA
    )
  ),
  # _HLTHPLN: has any health insurance (1 yes, 2 no, 9 no answer).
  insured = ifelse(
    brfss[["_HLTHPLN"]] %in% 1:2, as.numeric(brfss[["_HLTHPLN"]] == 1), NA
  ),
  weight = brfss[["_LLCPWT"]],
  stratum = brfss[["_STSTR"]]
)

# Weighted percentage of `outcome` among women of each age, and its standard
# error.
sys.source(
  "tools/regression-discontinuity/weighted_percent.R",
  envir = environment()
)
stratum_size <- table(answers$stratum)
# nolint start: object_usage_linter. The file above defines weighted_percent().
percent_at <- function(this_age, outcome) {
  y <- answers[[outcome]]
  chosen <- which(answers$female & answers$age == this_age & !is.na(y))
  weighted_percent(
    y[chosen], answers$weight[chosen], answers$stratum[chosen], stratum_size
  )
}
# nolint end
ages <- 30:50
mammogram <- vapply(ages, percent_at, numeric(2), outcome = "past_year")
insured <- vapply(ages, percent_at, numeric(2), outcome = "insured")
by_age <- data.frame(
  age = ages,
  women = vapply(ages, function(this_age) {
    sum(answers$female & answers$age == this_age, na.rm = TRUE)
  }, numeric(1)),
  mammogram = round(mammogram["percent", ], 2),
  mammogram_se = round(mammogram["se", ], 2),
  insured = round(insured["percent", ], 2),
  insured_se = round(insured["se", ], 2)
)
utils::write.csv(
  by_age, "tools/regression-discontinuity/mammography_by_age.csv",
  row.names = FALSE
)
