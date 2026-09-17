# ==============================================================================
# 02_empirical.R
# Empirical application (Section 6): rolling 60-month training and 36-month
# test windows over the Fama-French 12 industry portfolios.
#
# Input:  output/results/excess_returns.rds
# Output: output/results/empirical_windows.rds
# ==============================================================================

source(file.path("code", "00_setup.R"))

excess_returns <- readRDS(files$excess_returns)

log_msg("Evaluating empirical rolling windows")
empirical <- rolling_windows(
  excess_returns$returns,
  train_len   = config$train_len,
  test_len    = config$test_len,
  step        = config$step,
  ridge_alpha = config$ridge_alpha,
  gammas      = config$gammas,
  tangency_normalization = config$tangency_normalization$empirical,
  dates       = excess_returns$dates
)

saveRDS(empirical, files$empirical)
log_msg("Empirical windows: ", nrow(empirical), " (test windows starting ",
        format(min(empirical$date), "%b %Y"), " to ",
        format(max(empirical$date), "%b %Y"), ")")
