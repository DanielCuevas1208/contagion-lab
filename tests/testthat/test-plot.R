test_that("plot_case_curves returns a ggplot", {
  result <- run_comparison(seir_params(duration = 60),
                           agent_params(duration = 60, seed = 7))
  plot <- plot_case_curves(result)
  expect_s3_class(plot, "ggplot")
  expect_equal(nrow(plot$data), 122)
  expect_equal(unique(plot$data$model), c("compartment", "agent"))
})

test_that("plot_case_curves accepts a single model run", {
  compartment <- run_seir(seir_params(duration = 60))
  plot <- plot_case_curves(compartment)
  expect_s3_class(plot, "ggplot")
})

test_that("plot_case_curves accepts a stochastic model run", {
  stochastic <- run_stochastic_seir(stoch_params(duration = 60, seed = 7))
  plot <- plot_case_curves(stochastic)
  expect_s3_class(plot, "ggplot")
  expect_equal(unique(plot$data$model), "stochastic")
})

test_that("plot_case_curves plots a three way comparison", {
  result <- run_comparison(
    seir_params(duration = 60),
    agent_params(duration = 60, seed = 7),
    stochastic_params = stoch_params(duration = 60, seed = 7)
  )
  plot <- plot_case_curves(result)
  expect_s3_class(plot, "ggplot")
  expect_equal(nrow(plot$data), 3 * 61)
  expect_equal(unique(plot$data$model),
               c("compartment", "agent", "stochastic"))
})

test_that("plot_case_curves rejects a data frame without a model column", {
  expect_error(plot_case_curves(data.frame(time = 1, cases = 2)),
               "model column")
})

test_that("plot_states returns a ggplot with four panels", {
  result <- run_comparison(seir_params(duration = 60),
                           agent_params(duration = 60, seed = 7))
  plot <- plot_states(result)
  expect_s3_class(plot, "ggplot")
  expect_equal(length(unique(plot$data$state)), 4)
})
