#' contagionlab: Compartment and agent models of disease spread
#'
#' `contagionlab` simulates how a disease spreads through a population.
#' It provides an SEIR compartment model, a stochastic SEIR compartment
#' model, and a small agent based model on a contact network. You can
#' add interventions such as vaccination and distancing. You can also
#' fit model parameters from a case count series.
#'
#' The models share one data layout. Each run returns a
#' [contagion_sim] object with a tidy data frame. The data frame has
#' the columns `time`, `susceptible`, `exposed`, `infectious`,
#' `recovered`, `cumulative_cases`, and `cases`.
#'
#' @keywords internal
#' @importFrom rlang .data
#' @importFrom stats runif
#' @importFrom utils tail
"_PACKAGE"
