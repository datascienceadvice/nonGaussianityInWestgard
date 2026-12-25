# Run the complete analysis. The full simulation can take a long time.
source("R/tables.R")

if (!file.exists("results/tolerance_factors.csv")) {
  source("R/run_tolerance_table.R")
}
source("R/run_table1.R")

# Core tests use the tolerance table and must pass before the long runs.
source("R/tests.R")

if (!file.exists("results/null_grid.csv")) {
  source("R/run_null_grid.R")
}
if (!file.exists("results/bridge_summary.csv")) {
  source("R/run_bridge.R")
}
if (!file.exists("results/fig1_lab_pfr.rds")) {
  source("R/run_fig1_data.R")
}
if (!file.exists("results/six_sigma_tradeoff.csv")) {
  source("R/six_sigma.R")
  ss <- run_six_sigma()
  write.csv(ss, "results/six_sigma_tradeoff.csv", row.names = FALSE)
}
if (file.exists("R/make_figures.R")) {
  source("R/make_figures.R")
}
source("R/summarize.R")
