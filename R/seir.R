#' Run the SEIR compartment model
#'
#' Simulates an outbreak with a susceptible-exposed-infectious-recovered
#' (SEIR) compartment model. The model uses a fixed step Runge-Kutta
#' integrator, so results are deterministic.
#'
#' The state vector holds five values in this order: susceptible,
#' exposed, infectious, recovered, and cumulative cases. The
#' cumulative cases count every infection since the start.
#'
#' @param params Parameter set from [seir_params()].
#'
#' @return A `contagion_sim` object with the run data and parameters.
#'   The data frame has one row per day with these columns: `time`,
#'   `susceptible`, `exposed`, `infectious`, `recovered`,
#'   `cumulative_cases`, and `cases`. The `cases` column is the daily
#'   incidence.
#' @seealso [seir_params()], [run_comparison()], [plot_case_curves()]
#' @export
#' @examples
#' result <- run_seir(seir_params(beta = 0.4, duration = 60))
#' head(result$data)
run_seir <- function(params = seir_params()) {
  p <- params
  N <- p$N
  state0 <- c(
    susceptible = N - p$init_exposed - p$init_infectious,
    exposed = p$init_exposed,
    infectious = p$init_infectious,
    recovered = 0,
    cumulative_cases = p$init_exposed + p$init_infectious
  )

  events <- vaccination_events(p)
  deriv <- function(t, state) {
    S <- state[1]
    E <- state[2]
    I <- state[3]
    beta <- beta_at(t, p)
    force <- beta * S * I / N
    c(
      susceptible = -force,
      exposed = force - p$sigma * E,
      infectious = p$sigma * E - p$gamma * I,
      recovered = p$gamma * I,
      cumulative_cases = force
    )
  }

  times <- seq.int(0L, p$duration)
  m <- integrate_rk4(state0, deriv, times, p$dt, events)
  df <- data.frame(
    time = times,
    susceptible = m[, "susceptible"],
    exposed = m[, "exposed"],
    infectious = m[, "infectious"],
    recovered = m[, "recovered"],
    cumulative_cases = m[, "cumulative_cases"]
  )
  df$cases <- c(0, diff(df$cumulative_cases))

  structure(
    list(data = df, params = p, model = "compartment"),
    class = c("contagion_sim", "list")
  )
}

vaccination_events <- function(params) {
  events <- list()
  if (is.null(params$interventions)) {
    return(events)
  }
  N <- params$N
  for (intervention in params$interventions) {
    if (intervention$type == "vaccination") {
      coverage <- intervention$coverage
      efficacy <- intervention$efficacy
      events[[length(events) + 1L]] <- list(
        time = intervention$time,
        apply = function(state) {
          move <- min(state[1], round(N * coverage * efficacy))
          state[1] <- state[1] - move
          state[4] <- state[4] + move
          state
        }
      )
    }
  }
  events
}

beta_at <- function(t, params) {
  beta <- params$beta
  if (!is.null(params$interventions)) {
    for (intervention in params$interventions) {
      if (intervention$type == "distancing" && t >= intervention$time) {
        beta <- beta * (1 - intervention$effect)
      }
    }
  }
  beta
}
