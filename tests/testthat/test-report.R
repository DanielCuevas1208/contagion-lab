test_that("write_report writes a file with the main sections", {
  result <- run_comparison(seir_params(duration = 60),
                           agent_params(duration = 60, seed = 7))
  path <- tempfile(fileext = ".md")
  on.exit(unlink(path))
  returned <- write_report(result, path = path)
  expect_equal(returned, path)
  lines <- readLines(path)
  expect_true(any(grepl("^# ", lines)))
  expect_true(any(grepl("^## Purpose", lines)))
  expect_true(any(grepl("^## Results", lines)))
  expect_true(any(grepl("^## Model parameters", lines)))
  expect_true(any(grepl("compartment", lines, ignore.case = TRUE)))
  expect_true(any(grepl("agent", lines, ignore.case = TRUE)))
})

test_that("write_report includes fitted parameters", {
  result <- run_comparison(seir_params(duration = 60),
                           agent_params(duration = 60, seed = 7))
  fit <- fit_seir(flu_cases$cases[1:30], N = 10000)
  path <- tempfile(fileext = ".md")
  on.exit(unlink(path))
  write_report(result, path = path, fit = fit)
  lines <- readLines(path)
  expect_true(any(grepl("^## Fitted parameters", lines)))
  expect_true(any(grepl("Fitted transmission rate", lines)))
})

test_that("write_report accepts a single model run", {
  compartment <- run_seir(seir_params(duration = 60))
  path <- tempfile(fileext = ".md")
  on.exit(unlink(path))
  write_report(compartment, path = path)
  lines <- readLines(path)
  expect_true(any(grepl("SEIR", lines)))
})

test_that("write_report accepts a stochastic model run", {
  stochastic <- run_stochastic_seir(stoch_params(duration = 60, seed = 7))
  path <- tempfile(fileext = ".md")
  on.exit(unlink(path))
  write_report(stochastic, path = path)
  lines <- readLines(path)
  expect_true(any(grepl("Stochastic", lines)))
})

test_that("write_report includes a stochastic model in a comparison", {
  result <- run_comparison(
    seir_params(duration = 60),
    agent_params(duration = 60, seed = 7),
    stochastic_params = stoch_params(duration = 60, seed = 7)
  )
  path <- tempfile(fileext = ".md")
  on.exit(unlink(path))
  write_report(result, path = path)
  lines <- readLines(path)
  expect_true(any(grepl("Stochastic compartment model", lines)))
  expect_true(any(grepl("stochastic", lines, ignore.case = TRUE)))
})

test_that("write_report rejects invalid input", {
  expect_error(write_report(list()), "comparison or a model result")
})
