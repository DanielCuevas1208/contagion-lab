#' Fit SEIR parameters to a case count series
#'
#' Estimates the transmission rate and the recovery rate from a daily
#' case count series. The method minimizes the mean squared error
#' between the model output and the observed cases. The model is
#' deterministic, so the fit is reproducible.
#'
#' The initial number of exposed people strongly affects the timing of
#' the curve. The method tries a set of candidate values and keeps the
#' best fit. You can fix the value with the `init_exposed` argument.
#' The method fits over the log of each parameter to keep all fitted
#' values positive. Each candidate fit runs a Nelder-Mead search and
#' then a BFGS search.
#'
#' @param cases Daily case counts as a numeric vector.
#' @param times Day for each case count. The default is
#'   `0:(length(cases) - 1)`.
#' @param N Population size used by the model.
#' @param beta0 Initial guess for the transmission rate.
#' @param sigma Rate at which exposed people become infectious. This
#'   value stays fixed during the fit.
#' @param gamma0 Initial guess for the recovery rate.
#' @param init_exposed Optional fixed number of exposed people at the
#'   start. When NULL, the method searches a set of candidates.
#' @param dt Step size in days for the integrator.
#' @param maxit Maximum number of iterations for each search.
#'
#' @return A `contagion_fit` object with fitted values and fit quality.
#'   The object holds `beta`, `sigma`, `gamma`, `init_exposed`, `sse`,
#'   `r_squared`, and `converged`.
#' @seealso [run_seir()], [flu_cases]
#' @export
#' @examples
#' fit <- fit_seir(flu_cases$cases, N = 10000)
#' fit$beta
fit_seir <- function(cases, times = NULL, N, beta0 = 0.5, sigma = 1 / 2,
                     gamma0 = 1 / 6, init_exposed = NULL, dt = 0.25,
                     maxit = 2000) {
  cases <- as.numeric(cases)
  if (length(cases) < 5) {
    stop("Provide at least five case counts.")
  }
  if (anyNA(cases)) {
    stop("case counts cannot contain missing values.")
  }
  if (is.null(times)) {
    times <- seq_along(cases) - 1
  }
  times <- as.numeric(times)
  if (length(times) != length(cases)) {
    stop("cases and times must have the same length.")
  }
  assert_number(N, lower = 2)
  assert_number(beta0, lower = 0)
  assert_number(sigma, lower = 0)
  assert_number(gamma0, lower = 0)
  assert_number(dt, lower = 1e-4)
  assert_number(maxit, lower = 10)

  duration <- max(times) + 1
  peak <- max(cases)

  if (!is.null(init_exposed)) {
    assert_number(init_exposed, lower = 1)
    if (init_exposed >= N) {
      stop("init_exposed must be smaller than N.")
    }
    candidates <- as.integer(init_exposed)
    searched <- FALSE
  } else {
    candidates <- candidate_seed_values(peak, N)
    searched <- TRUE
  }

  predicted_cases <- function(beta, gamma, seed_count) {
    run <- run_seir(seir_params(
      N = N,
      beta = beta,
      sigma = sigma,
      gamma = gamma,
      init_exposed = seed_count,
      duration = duration,
      dt = dt
    ))
    run$data$cases[times + 1]
  }

  objective <- function(par, seed_count) {
    beta <- exp(par[1])
    gamma <- exp(par[2])
    mean((predicted_cases(beta, gamma, seed_count) - cases)^2)
  }

  best <- NULL
  for (seed_count in candidates) {
    start <- c(log(beta0), log(gamma0))
    first <- stats::optim(start, objective, seed_count = seed_count,
                          method = "Nelder-Mead",
                          control = list(maxit = maxit, reltol = 1e-10))
    second <- stats::optim(first$par, objective, seed_count = seed_count,
                           method = "BFGS",
                           control = list(maxit = maxit, reltol = 1e-12))
    candidate_fit <- list(
      beta = exp(second$par[1]),
      gamma = exp(second$par[2]),
      init_exposed = seed_count,
      sse = second$value,
      converged = second$convergence == 0
    )
    if (is.null(best) || candidate_fit$sse < best$sse) {
      best <- candidate_fit
    }
  }

  beta <- best$beta
  gamma <- best$gamma
  init_exposed <- best$init_exposed
  fitted <- predicted_cases(beta, gamma, init_exposed)

  sse <- best$sse * length(cases)
  sst <- sum((cases - mean(cases))^2)
  r_squared <- if (sst > 0) 1 - sse / sst else NA_real_

  structure(
    list(
      beta = beta,
      sigma = sigma,
      gamma = gamma,
      init_exposed = init_exposed,
      init_exposed_searched = searched,
      sse = sse,
      r_squared = r_squared,
      converged = best$converged,
      times = times,
      fitted_cases = fitted,
      observed_cases = cases
    ),
    class = c("contagion_fit", "list")
  )
}

candidate_seed_values <- function(peak, N) {
  if (peak <= 0) {
    return(1)
  }
  scaled <- unique(round(peak * c(0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.4)))
  values <- sort(unique(c(1, 2, 5, 10, 20, scaled)))
  values <- values[values >= 1 & values < N]
  if (length(values) == 0) {
    values <- 1
  }
  as.integer(values)
}

#' Print a fitted parameter set
#'
#' @param x A `contagion_fit` object.
#' @param ... Further arguments passed to print.
#' @export
#' @keywords internal
print.contagion_fit <- function(x, ...) {
  cat("Fitted SEIR parameters\n")
  cat("  beta          :", format(x$beta, digits = 4), "\n")
  cat("  sigma (fixed) :", format(x$sigma, digits = 4), "\n")
  cat("  gamma         :", format(x$gamma, digits = 4), "\n")
  cat("  init_exposed  :", format(x$init_exposed, digits = 4), "\n")
  cat("  R-squared     :", format(x$r_squared, digits = 4), "\n")
  cat("  SSE           :", format(x$sse, digits = 4), "\n")
  if (x$converged) {
    cat("  converged     : yes\n")
  } else {
    cat("  converged     : no\n")
  }
  invisible(x)
}
