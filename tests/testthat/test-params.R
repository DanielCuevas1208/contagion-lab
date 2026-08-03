test_that("seir_params returns defaults", {
  params <- seir_params()
  expect_equal(params$N, 10000)
  expect_equal(params$beta, 0.5)
  expect_equal(params$sigma, 0.5)
  expect_equal(params$gamma, 1 / 6)
  expect_equal(params$duration, 90)
  expect_null(params$interventions)
})

test_that("seir_params validates its inputs", {
  expect_error(seir_params(N = 1), "at least")
  expect_error(seir_params(N = 10, init_exposed = 9, init_infectious = 9),
               "fewer than")
  expect_error(seir_params(duration = 0), "at least")
  expect_error(seir_params(beta = -1), "at least")
})

test_that("agent_params returns defaults", {
  params <- agent_params()
  expect_equal(params$N, 500)
  expect_equal(params$degree, 6)
  expect_equal(params$transmission_prob, 0.04)
  expect_equal(params$seed, 1)
})

test_that("agent_params validates its inputs", {
  expect_error(agent_params(degree = 5), "even")
  expect_error(agent_params(degree = 8, N = 6), "smaller")
  expect_error(agent_params(transmission_prob = 2), "at most")
  expect_error(agent_params(N = 10, init_exposed = 6, init_infectious = 6),
               "fewer than")
})

test_that("intervention builders return the right fields", {
  vaccine <- vaccination(time = 30, coverage = 0.6, efficacy = 0.9)
  expect_equal(vaccine$type, "vaccination")
  expect_equal(vaccine$coverage, 0.6)

  distance <- distancing(time = 40, effect = 0.4)
  expect_equal(distance$type, "distancing")
  expect_equal(distance$effect, 0.4)

  expect_error(vaccination(coverage = 2), "at most")
  expect_error(distancing(effect = -1), "at least")
})

test_that("seir_params rejects bad interventions", {
  expect_error(seir_params(interventions = list(list(type = "spray"))),
               "Unknown intervention type")
  expect_error(seir_params(interventions = list(list(no_type = TRUE))),
               "must be built with")
  expect_error(seir_params(interventions = "vaccine"), "list")
})
