test_that("SEIR conserves the population", {
  result <- run_seir(seir_params(beta = 0.4, duration = 60))
  total <- result$data$susceptible +
    result$data$exposed +
    result$data$infectious +
    result$data$recovered
  expect_equal(total, rep(10000, 61))
})

test_that("SEIR keeps every compartment non negative", {
  result <- run_seir(seir_params(beta = 0.9, duration = 90))
  for (column in c("susceptible", "exposed", "infectious", "recovered")) {
    expect_true(all(result$data[[column]] >= -1e-9))
  }
})

test_that("SEIR has no new cases when beta is zero", {
  result <- run_seir(seir_params(beta = 0, duration = 40))
  expect_equal(result$data$cases, rep(0, 41))
  expect_equal(result$data$cumulative_cases, rep(10, 41))
  expect_equal(result$data$susceptible, rep(9990, 41))
})

test_that("SEIR produces a peaked epidemic curve", {
  result <- run_seir(seir_params(beta = 0.4, duration = 80))
  cases <- result$data$cases
  peak <- which.max(cases)
  expect_gt(peak, 1)
  expect_lt(peak, length(cases))
  expect_true(all(diff(cases[seq_len(peak)]) >= -1e-9))
})

test_that("SEIR is deterministic", {
  first <- run_seir(seir_params(beta = 0.4, duration = 60))
  second <- run_seir(seir_params(beta = 0.4, duration = 60))
  expect_equal(first$data, second$data)
})

test_that("vaccination lowers the total cases", {
  baseline <- run_seir(seir_params(beta = 0.5, duration = 90))
  with_vaccine <- run_seir(seir_params(
    beta = 0.5, duration = 90,
    interventions = list(vaccination(time = 30, coverage = 0.5, efficacy = 0.9))
  ))
  expect_lt(sum(with_vaccine$data$cases), sum(baseline$data$cases))
})

test_that("distancing lowers the peak cases", {
  baseline <- run_seir(seir_params(beta = 0.5, duration = 90))
  with_distance <- run_seir(seir_params(
    beta = 0.5, duration = 90,
    interventions = list(distancing(time = 30, effect = 0.5))
  ))
  expect_lt(max(with_distance$data$cases), max(baseline$data$cases))
})

test_that("SEIR reports daily incidence from cumulative cases", {
  result <- run_seir(seir_params(duration = 30))
  expect_equal(result$data$cases,
               c(0, diff(result$data$cumulative_cases)))
})
