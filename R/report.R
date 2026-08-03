#' Write a report for a model run
#'
#' Writes a Markdown report with the parameters and results of a
#' comparison. The report has a purpose, a parameter section for each
#' model, a results table, and a notes section. You can add fitted
#' parameters with the `fit` argument.
#'
#' @param x A `contagion_comparison` object or a `contagion_sim`
#'   object.
#' @param path Path of the report file.
#' @param fit Optional `contagion_fit` object from [fit_seir()].
#' @param title Title of the report.
#'
#' @return The path of the report, invisibly.
#' @seealso [run_comparison()], [fit_seir()]
#' @export
#' @examples
#' result <- run_comparison(seir_params(duration = 60),
#'                          agent_params(duration = 60, seed = 7))
#' write_report(result, tempfile(fileext = ".md"))
write_report <- function(x, path = "report.md", fit = NULL,
                         title = "Disease spread comparison") {
  comparison <- as_comparison(x)
  lines <- c(
    sprintf("# %s", title),
    "",
    sprintf("Generated on %s with contagionlab version %s.",
            format(Sys.Date(), "%Y-%m-%d"),
            as.character(utils::packageVersion("contagionlab"))),
    "",
    "## Purpose",
    "",
    "This report compares ways to simulate disease spread in a population.",
    "The compartment model tracks whole groups over time.",
    "The stochastic model tracks the same groups with random variation.",
    "The agent based model tracks each person on a contact network.",
    ""
  )

  lines <- c(lines, "## Model parameters", "")
  labels <- c(compartment = "SEIR compartment model",
              agent = "Agent based model",
              stochastic = "Stochastic compartment model")
  for (model in c("compartment", "agent", "stochastic")) {
    if (!is.null(comparison[[model]])) {
      lines <- c(
        lines,
        sprintf("### %s", labels[[model]]),
        "",
        parameter_table(comparison$params[[model]]),
        ""
      )
    }
  }

  lines <- c(lines, "## Results", "", "### Summary", "",
             md_table(format_metrics(comparison$metrics)),
             "",
             "### Case curves",
             "",
             "The daily new cases for each model form the case curves.",
             "The curves show when the outbreak peaks and how fast it ends.",
             "Plot them with plot_case_curves().",
             ""
  )

  if (!is.null(fit)) {
    lines <- c(
      lines,
      "## Fitted parameters",
      "",
      "The case count series was used to fit an SEIR model.",
      sprintf("Fitted transmission rate beta: %s.", fmt(fit$beta)),
      sprintf("Fitted recovery rate gamma: %s.", fmt(fit$gamma)),
      sprintf("Fitted initial exposed count: %s.", fmt(fit$init_exposed)),
      sprintf("Coefficient of determination R-squared: %s.", fmt(fit$r_squared)),
      if (fit$converged) "The fit converged." else "The fit did not converge.",
      ""
    )
  }

  lines <- c(lines, "## Notes", "",
             "Results are deterministic for a fixed seed.",
             "The compartment model uses a fixed step Runge-Kutta integrator.",
             "The stochastic model draws each day from a binomial distribution.",
             "The agent based model uses the seed in its parameter set.",
             "",
             "Rerun the analysis to confirm the values above."
  )

  writeLines(lines, con = path, useBytes = FALSE)
  invisible(path)
}

as_comparison <- function(x) {
  if (inherits(x, "contagion_comparison")) {
    return(x)
  }
  if (inherits(x, "contagion_sim")) {
    combined <- transform(x$data, model = x$model)
    metrics <- cbind(model = x$model, sim_metrics(x$data))
    return(structure(
      list(
        compartment = if (x$model == "compartment") x else NULL,
        agent = if (x$model == "agent") x else NULL,
        stochastic = if (x$model == "stochastic") x else NULL,
        combined = combined,
        metrics = metrics,
        params = stats::setNames(list(x$params), x$model)
      ),
      class = "contagion_comparison"
    ))
  }
  stop("x must be a comparison or a model result.")
}

parameter_table <- function(params) {
  entries <- params
  entries$interventions <- NULL
  rows <- data.frame(
    parameter = names(entries),
    value = vapply(entries, format, character(1), digits = 6)
  )
  rows$value <- ifelse(rows$value == "NULL", "none", rows$value)
  md_table(rows)
}

md_table <- function(data) {
  headers <- names(data)
  lines <- c(
    paste(headers, collapse = " | "),
    paste(rep("---", length(headers)), collapse = " | ")
  )
  for (i in seq_len(nrow(data))) {
    row <- md_format(unlist(data[i, ], use.names = FALSE))
    lines <- c(lines, paste(row, collapse = " | "))
  }
  lines
}

format_metrics <- function(metrics) {
  numeric_columns <- vapply(metrics, is.numeric, logical(1))
  for (column in names(metrics)[numeric_columns]) {
    values <- metrics[[column]]
    metrics[[column]] <- ifelse(values == round(values),
                                as.character(round(values)),
                                sprintf("%.1f", values))
  }
  metrics
}

md_format <- function(x) {
  if (is.numeric(x)) {
    if (all(x == round(x))) {
      return(as.character(round(x)))
    }
    return(sprintf("%.2f", x))
  }
  as.character(x)
}

fmt <- function(x) {
  if (is.na(x)) {
    return("NA")
  }
  format(x, digits = 4, scientific = FALSE)
}
