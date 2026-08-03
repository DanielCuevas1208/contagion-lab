#' Run both models with matching scenarios
#'
#' Runs the SEIR compartment model and the agent based model, then
#' combines the results. The combined data frame is ready for plotting
#' and reporting. Pass `stochastic_params` to add a stochastic SEIR
#' run to the comparison.
#'
#' @param compartment_params Parameter set for [run_seir()] from
#'   [seir_params()].
#' @param agent_params Parameter set for [run_agent_model()] from
#'   [agent_params()].
#' @param stochastic_params Optional parameter set for
#'   [run_stochastic_seir()] from [stoch_params()]. When NULL, the
#'   comparison holds two models.
#'
#' @return A `contagion_comparison` object. It holds the compartment
#'   run, the agent run, an optional stochastic run, the combined data,
#'   a metrics table, and the parameter sets.
#' @seealso [run_seir()], [run_agent_model()], [run_stochastic_seir()],
#'   [plot_case_curves()], [write_report()]
#' @export
#' @examples
#' result <- run_comparison(
#'   seir_params(duration = 60),
#'   agent_params(duration = 60, seed = 7)
#' )
#' result$metrics
run_comparison <- function(compartment_params = seir_params(),
                           agent_params = agent_params(),
                           stochastic_params = NULL) {
  runs <- list(
    compartment = run_seir(compartment_params),
    agent = run_agent_model(agent_params)
  )
  model_params <- list(compartment = compartment_params, agent = agent_params)
  if (!is.null(stochastic_params)) {
    runs$stochastic <- run_stochastic_seir(stochastic_params)
    model_params$stochastic <- stochastic_params
  }

  combined <- do.call(rbind, lapply(names(runs), function(model) {
    transform(runs[[model]]$data, model = model)
  }))

  metrics <- do.call(rbind, lapply(names(runs), function(model) {
    cbind(model = model, sim_metrics(runs[[model]]$data))
  }))

  structure(
    list(
      compartment = runs$compartment,
      agent = runs$agent,
      stochastic = runs$stochastic,
      combined = combined,
      metrics = metrics,
      params = model_params
    ),
    class = c("contagion_comparison", "list")
  )
}

sim_metrics <- function(data) {
  active <- data$cases > 0
  data.frame(
    peak_cases = max(data$cases),
    peak_day = data$time[which.max(data$cases)],
    total_cases = sum(data$cases),
    final_susceptible = tail(data$susceptible, 1),
    final_infectious = tail(data$infectious, 1),
    outbreak_end_day = if (any(active)) max(data$time[active]) else NA_real_
  )
}

#' Compute summary metrics for a model run
#'
#' Returns a one row data frame with the peak daily cases, the day of
#' the peak, the total cases, the final susceptible and infectious
#' counts, and the last day with new cases.
#'
#' @param x A `contagion_comparison` object or a `contagion_sim`
#'   object.
#'
#' @return A data frame with one row per model.
#' @export
#' @examples
#' result <- run_comparison(seir_params(duration = 60),
#'                          agent_params(duration = 60, seed = 7))
#' metrics(result)
metrics <- function(x) {
  UseMethod("metrics")
}

#' @export
metrics.contagion_comparison <- function(x) {
  x$metrics
}

#' @export
metrics.contagion_sim <- function(x) {
  cbind(model = x$model, sim_metrics(x$data))
}

#' @export
print.contagion_comparison <- function(x, ...) {
  cat("Contagion comparison\n")
  cat("Models:", nrow(x$metrics), "\n")
  print(x$metrics, row.names = FALSE)
  invisible(x)
}

#' @export
print.contagion_sim <- function(x, ...) {
  cat("Contagion model run:", x$model, "\n")
  cat("Duration:", nrow(x$data) - 1, "days\n")
  cat("Total cases:", sum(x$data$cases), "\n")
  cat("Peak cases:", max(x$data$cases), "on day", x$data$time[which.max(x$data$cases)], "\n")
  invisible(x)
}
