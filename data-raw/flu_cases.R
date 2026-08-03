# Generates the flu_cases package data set.
# Run from the package root with: Rscript data-raw/flu_cases.R
# The output is data/flu_cases.rda.

source("R/params.R")
source("R/rk4.R")
source("R/seir.R")

flu_cases <- run_seir(seir_params(
  N = 10000,
  beta = 0.45,
  sigma = 1 / 2,
  gamma = 1 / 6,
  init_exposed = 10,
  duration = 90
))$data[, c("time", "cases")]

names(flu_cases) <- c("day", "cases")

dir.create("data", showWarnings = FALSE)
save(flu_cases, file = "data/flu_cases.rda", compress = "xz")
message("Wrote data/flu_cases.rda")
