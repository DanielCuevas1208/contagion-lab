test_that("agent model conserves the population", {
  result <- run_agent_model(agent_params(N = 200, duration = 40, seed = 1))
  total <- result$data$susceptible +
    result$data$exposed +
    result$data$infectious +
    result$data$recovered
  expect_equal(total, rep(200, 41))
})

test_that("agent model is deterministic for a fixed seed", {
  first <- run_agent_model(agent_params(N = 200, duration = 40, seed = 5))
  second <- run_agent_model(agent_params(N = 200, duration = 40, seed = 5))
  expect_equal(first$data, second$data)
})

test_that("agent model has no spread without transmission", {
  result <- run_agent_model(agent_params(
    N = 200, duration = 40, transmission_prob = 0, seed = 1
  ))
  expect_equal(sum(result$data$cases), 0)
})

test_that("agent model produces an epidemic on a connected network", {
  result <- run_agent_model(agent_params(
    N = 300, degree = 8, transmission_prob = 0.05,
    latent_days = 2, infectious_days = 6, duration = 60, seed = 3
  ))
  expect_gt(sum(result$data$cases), 0)
  expect_gt(max(result$data$cases), 0)
})

test_that("a regular ring network gives each node the requested degree", {
  edges <- watts_strogatz(n = 20, k = 4, p = 0)
  degrees <- table(c(edges$from, edges$to))
  expect_equal(as.numeric(degrees), rep(4, 20))
  expect_equal(nrow(edges), 40)
})

test_that("the network edge list has no duplicates", {
  edges <- watts_strogatz(n = 30, k = 6, p = 0.2)
  key <- paste(pmin(edges$from, edges$to), pmax(edges$from, edges$to))
  expect_equal(anyDuplicated(key), 0)
})

test_that("vaccination lowers the agent total cases", {
  baseline <- run_agent_model(agent_params(N = 300, duration = 60, seed = 4))
  with_vaccine <- run_agent_model(agent_params(
    N = 300, duration = 60, seed = 4,
    interventions = list(vaccination(time = 30, coverage = 0.5, efficacy = 0.9))
  ))
  expect_lt(sum(with_vaccine$data$cases), sum(baseline$data$cases))
})

test_that("agent model reports daily incidence", {
  result <- run_agent_model(agent_params(N = 200, duration = 30, seed = 9))
  expect_equal(diff(result$data$cumulative_cases), result$data$cases[-1])
})
