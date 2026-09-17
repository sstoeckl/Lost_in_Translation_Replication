# ==============================================================================
# _run_all.R
# Lost in Translation? Risk-Adjusting RMSE for Economic Forecast Performance
# Salcher, Stöckl & Hanke (2026), Journal of Forecasting, doi:10.1002/for.70134
#
# Runs the complete pipeline from the project root:
#   Rscript code/_run_all.R
#
# Runtime: ~15-25 minutes, dominated by the simulation (03_simulation.R).
# ==============================================================================

steps <- c(
  "01_data.R",                # excess returns, FF 12 industries 1964-2023
  "02_empirical.R",           # rolling windows on empirical data
  "03_simulation.R",          # rolling windows on 100,000 simulated months
  "04_tables.R",              # Tables 1-5, A1, A2
  "05_figures.R",             # Figures 1-4
  "06_compare_with_paper.R"   # deviations from the published values
)

source(file.path("code", "00_setup.R"))

start <- Sys.time()
for (step in steps) {
  message("\n==== ", step, " ====")
  source(file.path("code", step), local = new.env())
}

writeLines(capture.output(sessionInfo()),
           file.path(paths$output, "session_info.txt"))

message("\nPipeline finished in ",
        round(as.numeric(difftime(Sys.time(), start, units = "mins")), 1),
        " minutes.")
