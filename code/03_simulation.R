# ==============================================================================
# 03_simulation.R
# Monte Carlo simulation (Sections 4.2 and 5): multivariate normal returns
# calibrated to the Fama-French 12 industry portfolios, standardized so that
# the simulated sample has exactly the calibrated mean and covariance.
#
# The simulated months are evaluated with the same rolling 60/36-month
# training/test windows as the empirical data (see README).
#
# Input:  output/results/excess_returns.rds
# Output: output/results/simulated_windows.rds
# Runtime: roughly 10-20 minutes (single core)
# ==============================================================================

source(file.path("code", "00_setup.R"))

if (file.exists(files$simulated) && !config$force_recompute) {
  log_msg("Simulated windows already exist; set config$force_recompute = TRUE ",
          "to recompute: ", files$simulated)
} else {
  excess_returns <- readRDS(files$excess_returns)

  mu    <- colMeans(excess_returns$returns, na.rm = TRUE)
  Sigma <- cov(excess_returns$returns, use = "pairwise.complete.obs")

  log_msg("Simulating ", format(config$n_sim, big.mark = ",", scientific = FALSE), " months")
  sim_returns <- simulate_returns(config$n_sim, mu, Sigma, config$sim_seed)

  stopifnot(
    max(abs(colMeans(sim_returns) - mu)) < 1e-12,
    max(abs(cov(sim_returns) - Sigma)) < 1e-12
  )

  log_msg("Evaluating simulated rolling windows")
  simulated <- rolling_windows(
    sim_returns,
    train_len   = config$train_len,
    test_len    = config$test_len,
    step        = config$step,
    ridge_alpha = config$ridge_alpha,
    gammas      = config$gammas,
    tangency_normalization = config$tangency_normalization$simulation
  )

  saveRDS(simulated, files$simulated)
  log_msg("Simulated windows: ", format(nrow(simulated), big.mark = ","))
}
