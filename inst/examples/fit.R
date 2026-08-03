# Fit SEIR parameters to the bundled case count series.
# Run from the package root with: Rscript inst/examples/fit.R

library(contagionlab)

data(flu_cases)
fit <- fit_seir(flu_cases$cases, N = 10000)
print(fit)

comparison <- run_comparison(
  seir_params(
    N = 10000, beta = fit$beta, sigma = fit$sigma, gamma = fit$gamma,
    init_exposed = fit$init_exposed, duration = 90
  ),
  agent_params(duration = 90, seed = 42)
)

dir.create("plots", showWarnings = FALSE)
ggplot2::ggsave(
  "plots/fitted-case-curves.png",
  plot_case_curves(comparison),
  width = 7, height = 4, dpi = 150
)
