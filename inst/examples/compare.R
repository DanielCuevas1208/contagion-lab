# Compare the models, plot the case curves, and write a report.
# Run from the package root with: Rscript inst/examples/compare.R

library(contagionlab)

comparison <- run_comparison(
  seir_params(
    N = 10000, beta = 0.45, sigma = 1 / 2, gamma = 1 / 6,
    init_exposed = 10, duration = 90
  ),
  agent_params(
    N = 2000, degree = 10, transmission_prob = 0.1,
    latent_days = 2, infectious_days = 6,
    init_exposed = 10, duration = 90, seed = 42
  ),
  stochastic_params = stoch_params(
    N = 10000, beta = 0.45, sigma = 1 / 2, gamma = 1 / 6,
    init_exposed = 10, duration = 90, seed = 42
  )
)

print(comparison$metrics)

dir.create("plots", showWarnings = FALSE)
ggplot2::ggsave(
  "plots/case-curves.png",
  plot_case_curves(comparison),
  width = 7, height = 4, dpi = 150
)

write_report(comparison, path = "report.md")
cat("Wrote plots/case-curves.png and report.md\n")
