#' Plot the daily case curves
#'
#' Plots the daily case counts for each model on one chart. The plot
#' uses a line for each model. The function accepts a comparison
#' object, a single model result, or a data frame with a `model`
#' column.
#'
#' @param x A `contagion_comparison` object, a `contagion_sim` object,
#'   or a data frame.
#' @param ... Further arguments passed to [ggplot2::labs()].
#'
#' @return A ggplot object.
#' @seealso [run_comparison()], [run_seir()], [run_agent_model()]
#' @export
#' @examples
#' result <- run_comparison(seir_params(duration = 60),
#'                          agent_params(duration = 60, seed = 7))
#' plot_case_curves(result)
plot_case_curves <- function(x, ...) {
  data <- case_frame(x)
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data$time, y = .data$cases, color = .data$model)
  ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::scale_color_brewer(palette = "Set1") +
    ggplot2::labs(
      x = "Day",
      y = "Daily new cases",
      color = "Model",
      ...
    ) +
    ggplot2::theme_minimal()
}

#' Plot the state curves
#'
#' Plots the number of people in each disease state over time. The
#' plot has one panel per state. Each model appears as a separate
#' line.
#'
#' @param x A `contagion_comparison` object, a `contagion_sim` object,
#'   or a data frame.
#' @param ... Further arguments passed to [ggplot2::labs()].
#'
#' @return A ggplot object.
#' @seealso [plot_case_curves()]
#' @export
#' @examples
#' result <- run_comparison(seir_params(duration = 60),
#'                          agent_params(duration = 60, seed = 7))
#' plot_states(result)
plot_states <- function(x, ...) {
  data <- state_frame(x)
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data$time, y = .data$value, color = .data$model)
  ) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::facet_wrap(~ .data$state, scales = "free_y", ncol = 2) +
    ggplot2::scale_color_brewer(palette = "Set1") +
    ggplot2::labs(
      x = "Day",
      y = "People",
      color = "Model",
      ...
    ) +
    ggplot2::theme_minimal()
}

case_frame <- function(x) {
  if (inherits(x, "contagion_comparison")) {
    return(x$combined[, c("time", "cases", "model")])
  }
  if (inherits(x, "contagion_sim")) {
    return(transform(x$data[, c("time", "cases")], model = x$model))
  }
  if (is.data.frame(x)) {
    if (!("model" %in% names(x))) {
      stop("The data frame needs a model column.")
    }
    return(x)
  }
  stop("x must be a comparison, a model result, or a data frame.")
}

state_frame <- function(x) {
  data <- case_frame(x)
  states <- c("susceptible", "exposed", "infectious", "recovered")
  if (inherits(x, "contagion_comparison")) {
    source <- x$combined
  } else if (inherits(x, "contagion_sim")) {
    source <- transform(x$data, model = x$model)
  } else {
    source <- x
  }
  do.call(rbind, lapply(states, function(state) {
    data.frame(
      time = source$time,
      model = source$model,
      state = state,
      value = source[[state]]
    )
  }))
}
