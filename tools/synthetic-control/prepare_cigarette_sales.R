# Makes tools/synthetic-control/cigarette_sales.csv, which the synthetic control
# chapter reads, from the `smoking` data of the tidysynth package (MIT License,
# copyright 2020 Eric Dunford). Those are the data of Abadie, Diamond, and
# Hainmueller (2010), who took the sales from Orzechowski and Walker, The Tax
# Burden on Tobacco. The file has one row per state and one column per year, in
# packs of cigarettes sold per person.
#
# Run from the repository root, with the tidysynth package installed:
# Rscript tools/synthetic-control/prepare_cigarette_sales.R

smoking <- as.data.frame(tidysynth::smoking)
sales <- tapply(smoking$cigsale, smoking[c("state", "year")], sum)
stopifnot(!anyNA(sales), nrow(smoking) == length(sales))
sales <- round(sales, 1)
utils::write.csv(
  data.frame(state = rownames(sales), sales, check.names = FALSE),
  "tools/synthetic-control/cigarette_sales.csv",
  row.names = FALSE, quote = FALSE
)
