test_that("stochastic SEIR conserves the population", {
  result <- run_stochastic_seir(stoch_params(N = 2000, duration = 40, seed = 1))
  total <- result$data$susceptible +
    result$data$exposed +
    result$data$infectious +
    result$data$recovered
  expect_equal(total, rep(2000, 41))
})

test_that("stochastic SEIR is deterministic for a fixed seed", {
  first <- run_stochastic_seir(stoch_params(duration = 60, seed = 5))
  second <- run_stochastic_seir(stoch_params(duration = 60, seed = 5))
  expect_equal(first$data, second$data)
})

test_that("stochastic SEIR has no new cases when beta is zero", {
  result <- run_stochastic_seir(stoch_params(beta = 0, duration = 40, seed = 1))
  expect_equal(result$data$cases, rep(0, 41))
  expect_equal(result$data$susceptible, rep(9990, 41))
  expect_equal(result$data$cumulative_cases, rep(10, 41))
})

test_that("stochastic SEIR produces an epidemic with high transmission", {
  result <- run_stochastic_seir(stoch_params(beta = 0.8, duration = 90, seed = 3))
  expect_gt(sum(result$data$cases), 1000)
  expect_gt(max(result$data$cases), 50)
})

test_that("stochastic SEIR reports daily incidence from cumulative cases", {
  result <- run_stochastic_seir(stoch_params(duration = 30, seed = 9))
  expect_equal(result$data$cases, c(0, diff(result$data$cumulative_cases)))
})

test_that("higher transmission gives more cases", {
  low <- run_stochastic_seir(stoch_params(beta = 0.2, duration = 90, seed = 11))
  high <- run_stochastic_seir(stoch_params(beta = 0.6, duration = 90, seed = 11))
  expect_lt(sum(low$data$cases), sum(high$data$cases))
})

test_that("vaccination lowers the stochastic total cases", {
  baseline <- run_stochastic_seir(stoch_params(beta = 0.6, duration = 90, seed = 4))
  with_vaccine <- run_stochastic_seir(stoch_params(
    beta = 0.6, duration = 90, seed = 4,
    interventions = list(vaccination(time = 30, coverage = 0.5, efficacy = 0.9))
  ))
  expect_lt(sum(with_vaccine$data$cases), sum(baseline$data$cases))
})

test_that("distancing lowers the stochastic peak cases", {
  baseline <- run_stochastic_seir(stoch_params(beta = 0.6, duration = 90, seed = 6))
  with_distance <- run_stochastic_seir(stoch_params(
    beta = 0.6, duration = 90, seed = 6,
    interventions = list(distancing(time = 30, effect = 0.5))
  ))
  expect_lt(max(with_distance$data$cases), max(baseline$data$cases))
})

test_that("stochastic model joins a three way comparison", {
  result <- run_comparison(
    seir_params(duration = 60),
    agent_params(duration = 60, seed = 7),
    stochastic_params = stoch_params(duration = 60, seed = 7)
  )
  expect_equal(unique(result$combined$model),
               c("compartment", "agent", "stochastic"))
  expect_equal(nrow(result$combined), 3 * 61)
  expect_equal(result$metrics$model,
               c("compartment", "agent", "stochastic"))
})

test_that("stoch_params validates its inputs", {
  expect_error(stoch_params(N = 1), "at least")
  expect_error(stoch_params(N = 10, init_exposed = 6, init_infectious = 6),
               "fewer than")
  expect_error(stoch_params(seed = -1), "at least")
  expect_error(stoch_params(interventions = "vaccine"), "list")
})
