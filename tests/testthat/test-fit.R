test_that("fitting recovers the generating parameters", {
  fit <- fit_seir(flu_cases$cases, N = 10000)
  expect_true(fit$converged)
  expect_equal(fit$beta, 0.45, tolerance = 0.02)
  expect_equal(fit$gamma, 1 / 6, tolerance = 0.02)
  expect_equal(fit$init_exposed, 10, tolerance = 0.5)
  expect_gt(fit$r_squared, 0.999)
})

test_that("fitting returns a fitted curve close to the data", {
  fit <- fit_seir(flu_cases$cases, N = 10000)
  expect_equal(fit$fitted_cases, flu_cases$cases, tolerance = 2)
})

test_that("fitting rejects short series", {
  expect_error(fit_seir(c(1, 2, 3), N = 10000), "at least five")
})

test_that("fitting rejects mismatched times", {
  expect_error(
    fit_seir(c(1, 2, 3, 4, 5, 6), times = 1:4, N = 10000),
    "same length"
  )
})

test_that("fitting uses the supplied times", {
  cases <- flu_cases$cases[1:31]
  times <- seq(0, 30)
  fit <- fit_seir(cases, times = times, N = 10000)
  expect_equal(length(fit$fitted_cases), 31)
})

test_that("fit object prints without error", {
  fit <- fit_seir(flu_cases$cases, N = 10000)
  expect_output(print(fit), "Fitted SEIR parameters")
})
