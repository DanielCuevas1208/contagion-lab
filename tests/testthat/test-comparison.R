test_that("comparison combines both models", {
  result <- run_comparison(
    seir_params(duration = 60),
    agent_params(duration = 60, seed = 7)
  )
  expect_equal(unique(result$combined$model), c("compartment", "agent"))
  expect_equal(nrow(result$combined), 2 * 61)
  expect_equal(result$metrics$model, c("compartment", "agent"))
  expect_equal(names(result$combined),
               c("time", "susceptible", "exposed", "infectious",
                 "recovered", "cumulative_cases", "cases", "model"))
})

test_that("comparison metrics match the underlying data", {
  compartment <- run_seir(seir_params(duration = 60))
  agent <- run_agent_model(agent_params(duration = 60, seed = 7))
  result <- run_comparison(seir_params(duration = 60),
                           agent_params(duration = 60, seed = 7))
  expect_equal(result$metrics$total_cases[1], sum(compartment$data$cases))
  expect_equal(result$metrics$total_cases[2], sum(agent$data$cases))
  expect_equal(result$metrics$peak_day[1],
               compartment$data$time[which.max(compartment$data$cases)])
})

test_that("metrics works on a single model run", {
  compartment <- run_seir(seir_params(duration = 60))
  metrics <- metrics(compartment)
  expect_equal(metrics$model, "compartment")
  expect_equal(metrics$peak_cases, max(compartment$data$cases))
})

test_that("simulation objects print without error", {
  expect_output(print(run_seir(seir_params(duration = 30))), "Contagion model run")
  expect_output(print(run_comparison(seir_params(duration = 30),
                                     agent_params(duration = 30, seed = 1))),
                "Contagion comparison")
})
