#' Parameters for the SEIR compartment model
#'
#' Builds and validates the parameter set for [run_seir()]. The SEIR
#' model divides the population into susceptible, exposed, infectious,
#' and recovered compartments.
#'
#' @param N Population size. Must be at least 2.
#' @param beta Transmission rate. This is the number of new infections
#'   caused per infectious person per day in a fully susceptible
#'   population.
#' @param sigma Rate at which exposed people become infectious. This is
#'   the inverse of the mean incubation period.
#' @param gamma Rate at which infectious people recover. This is the
#'   inverse of the mean infectious period.
#' @param init_exposed Number of exposed people at the start.
#' @param init_infectious Number of infectious people at the start.
#' @param duration Number of days to simulate.
#' @param dt Step size in days for the integrator.
#' @param interventions A list of intervention objects. Use
#'   [vaccination()] and [distancing()] to build them.
#'
#' @return A named list of parameters for [run_seir()].
#' @seealso [run_seir()], [vaccination()], [distancing()]
#' @export
#' @examples
#' seir_params(beta = 0.4, sigma = 1 / 2, gamma = 1 / 6, duration = 60)
seir_params <- function(N = 10000, beta = 0.5, sigma = 1 / 2, gamma = 1 / 6,
                        init_exposed = 10, init_infectious = 0,
                        duration = 90, dt = 0.25, interventions = NULL) {
  assert_number(N, lower = 2)
  assert_number(beta, lower = 0)
  assert_number(sigma, lower = 0)
  assert_number(gamma, lower = 0)
  assert_number(init_exposed, lower = 0)
  assert_number(init_infectious, lower = 0)
  assert_number(duration, lower = 1)
  assert_number(dt, lower = 1e-4)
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
    dt = dt,
    interventions = interventions
  )
}

#' Parameters for the agent based model
#'
#' Builds and validates the parameter set for [run_agent_model()]. The
#' agent based model tracks each person as an agent on a contact
#' network. Each agent has one state: susceptible, exposed,
#' infectious, or recovered.
#'
#' @param N Number of agents.
#' @param degree Average degree of the contact network. This is the
#'   number of contacts per agent. It must be even and less than `N`.
#' @param rewire_prob Probability of rewiring an edge in the network.
#'   This value must be between 0 and 1.
#' @param edges Optional contact network as a data frame of `from` and
#'   `to` columns. When NULL, the model builds a small world network
#'   with [watts_strogatz()].
#' @param transmission_prob Probability of infection per contact per
#'   day. This value must be between 0 and 1.
#' @param latent_days Number of days an exposed agent stays exposed.
#' @param infectious_days Number of days an infectious agent stays
#'   infectious.
#' @param init_exposed Number of exposed agents at the start.
#' @param init_infectious Number of infectious agents at the start.
#' @param duration Number of days to simulate.
#' @param interventions A list of intervention objects. Use
#'   [vaccination()] and [distancing()] to build them.
#' @param seed Seed for the random number generator. The model is
#'   deterministic for a given seed.
#'
#' @return A named list of parameters for [run_agent_model()].
#' @seealso [run_agent_model()], [watts_strogatz()]
#' @export
#' @examples
#' agent_params(transmission_prob = 0.04, latent_days = 2,
#'              infectious_days = 6, duration = 60, seed = 42)
agent_params <- function(N = 500, degree = 6, rewire_prob = 0.05,
                         edges = NULL, transmission_prob = 0.04,
                         latent_days = 2, infectious_days = 6,
                         init_exposed = 5, init_infectious = 0,
                         duration = 90, interventions = NULL, seed = 1) {
  assert_number(N, lower = 2)
  assert_number(degree, lower = 0)
  assert_number(rewire_prob, lower = 0, upper = 1)
  assert_number(transmission_prob, lower = 0, upper = 1)
  assert_number(latent_days, lower = 1)
  assert_number(infectious_days, lower = 1)
  assert_number(init_exposed, lower = 0)
  assert_number(init_infectious, lower = 0)
  assert_number(duration, lower = 1)
  assert_number(seed, lower = 0)
  if (init_exposed + init_infectious >= N) {
    stop("The initial cases must be fewer than the population size N.")
  }
  if (is.null(edges)) {
    if (degree %% 2 != 0) {
      stop("degree must be even for the default contact network.")
    }
    if (degree >= N) {
      stop("degree must be smaller than the number of agents N.")
    }
  }
  check_interventions(interventions)

  list(
    N = as.integer(N),
    degree = as.integer(degree),
    rewire_prob = rewire_prob,
    edges = edges,
    transmission_prob = transmission_prob,
    latent_days = as.integer(latent_days),
    infectious_days = as.integer(infectious_days),
    init_exposed = as.integer(init_exposed),
    init_infectious = as.integer(init_infectious),
    duration = as.integer(duration),
    interventions = interventions,
    seed = as.integer(seed)
  )
}

#' Define a vaccination intervention
#'
#' A vaccination intervention moves susceptible people into the
#' recovered compartment at one point in time. The vaccine only works
#' for a fraction of the people who receive it. That fraction is the
#' efficacy. Use the intervention in [seir_params()] or
#' [agent_params()].
#'
#' @param time Day on which the campaign runs. Use 0 for the start of
#'   the simulation.
#' @param coverage Fraction of the population that receives a dose.
#' @param efficacy Fraction of doses that provide immunity.
#'
#' @return An intervention object for use in a parameter set.
#' @seealso [distancing()]
#' @export
#' @examples
#' vaccination(time = 30, coverage = 0.6, efficacy = 0.9)
vaccination <- function(time = 0, coverage = 0.5, efficacy = 0.9) {
  assert_number(time, lower = 0)
  assert_number(coverage, lower = 0, upper = 1)
  assert_number(efficacy, lower = 0, upper = 1)
  list(type = "vaccination", time = time, coverage = coverage, efficacy = efficacy)
}

#' Define a distancing intervention
#'
#' A distancing intervention reduces transmission from one point in
#' time onward. Use the intervention in [seir_params()] or
#' [agent_params()].
#'
#' @param time Day on which the measure starts. Use 0 for the whole
#'   simulation.
#' @param effect Fraction by which transmission is reduced. A value of
#'   0.5 reduces transmission by half.
#'
#' @return An intervention object for use in a parameter set.
#' @seealso [vaccination()]
#' @export
#' @examples
#' distancing(time = 40, effect = 0.4)
distancing <- function(time = 0, effect = 0.3) {
  assert_number(time, lower = 0)
  assert_number(effect, lower = 0, upper = 1)
  list(type = "distancing", time = time, effect = effect)
}

assert_number <- function(x, lower = NULL, upper = NULL, arg = deparse(substitute(x))) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x)) {
    stop(sprintf("%s must be a single number.", arg))
  }
  if (!is.null(lower) && x < lower) {
    stop(sprintf("%s must be at least %s.", arg, lower))
  }
  if (!is.null(upper) && x > upper) {
    stop(sprintf("%s must be at most %s.", arg, upper))
  }
  invisible(x)
}

check_interventions <- function(interventions) {
  if (is.null(interventions)) {
    return(invisible(interventions))
  }
  if (!is.list(interventions)) {
    stop("interventions must be a list.")
  }
  for (intervention in interventions) {
    if (!is.list(intervention) || is.null(intervention$type)) {
      stop("Each intervention must be built with vaccination() or distancing().")
    }
    if (!intervention$type %in% c("vaccination", "distancing")) {
      stop(sprintf("Unknown intervention type: %s.", intervention$type))
    }
    if (is.null(intervention$time)) {
      stop("Each intervention needs a time.")
    }
  }
  invisible(interventions)
}
