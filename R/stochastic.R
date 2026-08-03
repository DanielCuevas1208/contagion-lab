#' Parameters for the stochastic SEIR compartment model
#'
#' Builds and validates the parameter set for [run_stochastic_seir()].
#' The model divides the population into whole groups, like the
#' deterministic SEIR model. Each day, the number of people moving
#' between states is drawn from a binomial distribution. The model is
#' deterministic for a fixed seed.
#'
#' @param N Population size. Must be at least 2.
#' @param beta Transmission rate. This is the expected number of new
#'   infections caused per infectious person per day in a fully
#'   susceptible population.
#' @param sigma Rate at which exposed people become infectious. This is
#'   the inverse of the mean incubation period.
#' @param gamma Rate at which infectious people recover. This is the
#'   inverse of the mean infectious period.
#' @param init_exposed Number of exposed people at the start.
#' @param init_infectious Number of infectious people at the start.
#' @param duration Number of days to simulate.
#' @param interventions A list of intervention objects. Use
#'   [vaccination()] and [distancing()] to build them.
#' @param seed Seed for the random number generator. The model is
#'   deterministic for a given seed.
#'
#' @return A named list of parameters for [run_stochastic_seir()].
#' @seealso [run_stochastic_seir()], [seir_params()], [vaccination()],
#'   [distancing()]
#' @export
#' @examples
#' stoch_params(beta = 0.4, duration = 60, seed = 7)
stoch_params <- function(N = 10000, beta = 0.5, sigma = 1 / 2, gamma = 1 / 6,
                         init_exposed = 10, init_infectious = 0,
                         duration = 90, interventions = NULL, seed = 1) {
  assert_number(N, lower = 2)
  assert_number(beta, lower = 0)
  assert_number(sigma, lower = 0)
  assert_number(gamma, lower = 0)
  assert_number(init_exposed, lower = 0)
  assert_number(init_infectious, lower = 0)
  assert_number(duration, lower = 1)
  assert_number(seed, lower = 0)
  if (init_exposed + init_infectious >= N) {
    stop("The initial cases must be fewer than the population size N.")
  }
  if (beta == 0 && sigma == 0 && gamma == 0) {
    stop("beta, sigma, and gamma cannot all be zero.")
  }
  check_interventions(interventions)

  list(
    N = as.integer(N),
    beta = beta,
    sigma = sigma,
    gamma = gamma,
    init_exposed = as.integer(init_exposed),
    init_infectious = as.integer(init_infectious),
    duration = as.integer(duration),
    interventions = interventions,
    seed = as.integer(seed)
  )
}

#' Run the stochastic SEIR compartment model
#'
#' Simulates an outbreak with a discrete time stochastic
#' susceptible-exposed-infectious-recovered (SEIR) model. The model
#' advances in daily steps. On each day, the number of new infections
#' is drawn from a binomial distribution with mean `beta * I / N`. The
#' number of exposed people who become infectious follows the mean
#' incubation period. The number of infectious people who recover
#' follows the mean infectious period.
#'
#' The model keeps the whole group counts, like the deterministic SEIR
#' model. The randomness comes from the daily draws. The model is
#' deterministic for a fixed seed.
#'
#' @param params Parameter set from [stoch_params()].
#'
#' @return A `contagion_sim` object with the run data and parameters.
#'   The data frame has one row per day with these columns: `time`,
#'   `susceptible`, `exposed`, `infectious`, `recovered`,
#'   `cumulative_cases`, and `cases`. The `cases` column is the daily
#'   incidence.
#' @seealso [stoch_params()], [run_seir()], [run_comparison()]
#' @export
#' @examples
#' result <- run_stochastic_seir(stoch_params(beta = 0.4, duration = 60, seed = 7))
#' head(result$data)
run_stochastic_seir <- function(params = stoch_params()) {
  p <- params
  set.seed(p$seed)
  N <- p$N

  S <- N - p$init_exposed - p$init_infectious
  E <- p$init_exposed
  I <- p$init_infectious
  R <- 0
  cumulative <- p$init_exposed + p$init_infectious

  # Vaccination runs once at its scheduled time.
  vaccinate <- function(coverage, efficacy) {
    move <- min(S, round(N * coverage * efficacy))
    if (move > 0) {
      S <<- S - move
      R <<- R + move
    }
  }

  for (intervention in p$interventions) {
    if (intervention$type == "vaccination" && intervention$time == 0) {
      vaccinate(intervention$coverage, intervention$efficacy)
    }
  }

  records <- vector("list", p$duration + 1L)
  record_counts <- function() {
    c(S, E, I, R, cumulative)
  }
  records[[1L]] <- c(record_counts(), cases = 0)

  for (day in seq_len(p$duration)) {
    for (intervention in p$interventions) {
      if (intervention$type == "vaccination" && intervention$time == day) {
        vaccinate(intervention$coverage, intervention$efficacy)
      }
    }

    factor <- transmission_factor(day, p)
    infection_prob <- 0
    if (I > 0 && factor > 0) {
      infection_prob <- 1 - exp(-p$beta * I / N * factor)
    }
    new_exposed <- 0L
    if (S > 0 && infection_prob > 0) {
      new_exposed <- stats::rbinom(1, S, infection_prob)
    }
    new_infectious <- 0L
    if (E > 0) {
      new_infectious <- stats::rbinom(1, E, 1 - exp(-p$sigma))
    }
    new_recovered <- 0L
    if (I > 0) {
      new_recovered <- stats::rbinom(1, I, 1 - exp(-p$gamma))
    }

    S <- S - new_exposed
    E <- E + new_exposed - new_infectious
    I <- I + new_infectious - new_recovered
    R <- R + new_recovered
    cumulative <- cumulative + new_exposed

    records[[day + 1L]] <- c(record_counts(), cases = new_exposed)
  }

  m <- do.call(rbind, records)
  df <- data.frame(
    time = seq.int(0L, p$duration),
    susceptible = m[, 1],
    exposed = m[, 2],
    infectious = m[, 3],
    recovered = m[, 4],
    cumulative_cases = m[, 5]
  )
  df$cases <- m[, 6]

  structure(
    list(data = df, params = p, model = "stochastic"),
    class = c("contagion_sim", "list")
  )
}
