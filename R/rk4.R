#' Integrate a system of ODEs with a fixed step
#'
#' Runs a fourth order Runge-Kutta integrator over a set of output
#' times. Discrete events can change the state at specific times.
#'
#' @param state0 Initial state vector.
#' @param deriv Function that returns the derivative given time and
#'   state.
#' @param times_out Output times as a numeric vector.
#' @param dt Step size in days.
#' @param events List of events. Each event is a list with `time` and
#'   `apply`. The `apply` entry is a function of the state vector.
#'
#' @return A matrix with one row per output time and one column per
#'   state.
#' @keywords internal
integrate_rk4 <- function(state0, deriv, times_out, dt, events = list()) {
  n_out <- length(times_out)
  n_states <- length(state0)
  if (n_out < 1) {
    stop("times_out must have at least one element.")
  }
  events <- events[order(vapply(events, `[[`, numeric(1), "time"))]
  event_times <- vapply(events, `[[`, numeric(1), "time")

  out <- matrix(0, nrow = n_out, ncol = n_states)
  if (!is.null(names(state0))) {
    colnames(out) <- names(state0)
  }
  out[1, ] <- state0
  state <- state0
  t <- times_out[1]
  event_index <- 1L

  for (i in seq.int(2L, n_out)) {
    target <- times_out[i]
    while (target - t > 1e-12) {
      h <- min(dt, target - t)
      k1 <- deriv(t, state)
      k2 <- deriv(t + h / 2, state + (h / 2) * k1)
      k3 <- deriv(t + h / 2, state + (h / 2) * k2)
      k4 <- deriv(t + h, state + h * k3)
      state <- state + (h / 6) * (k1 + 2 * k2 + 2 * k3 + k4)
      t <- t + h
      while (event_index <= length(events) && event_times[event_index] <= t + 1e-9) {
        state <- events[[event_index]]$apply(state)
        event_index <- event_index + 1L
      }
    }
    out[i, ] <- state
  }
  out
}
