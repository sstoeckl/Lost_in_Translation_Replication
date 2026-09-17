# ==============================================================================
# functions/sharpe_gap.R
# Rolling training/test windows: forecasts, portfolio weights, Sharpe-ratio gaps
# and forecast-accuracy metrics (Sections 3 and 4.2).
# ==============================================================================

#' Evaluate one training/test split.
#'
#' Moments estimated on `R_train` serve as forecasts for the test window
#' `R_test`. For each strategy, the realized Sharpe ratio of the forecast-based
#' weights is compared with the strategy's perfect-foresight Sharpe ratio, whose
#' weights use the realized test-window moments.
#'
#' @return named numeric vector: forecast errors, `sr_real_*`, `sr_oracle_*`,
#'   `sr_gap_*` for every strategy, and average training/test moments.
evaluate_window <- function(R_train, R_test, ridge_alpha = 0.20,
                            gammas = c(1, 3, 5),
                            tangency_normalization = "full_investment") {
  # Forecasts from the training window
  mu_hat        <- colMeans(R_train)
  Sigma_hat     <- cov(R_train)
  Sigma_hat_inv <- solve(Sigma_hat)
  Sigma_w_inv   <- ridge_inverse(R_train, ridge_alpha)  # used for weights

  # Realized moments of the test window
  mu        <- colMeans(R_test)
  Sigma     <- cov(R_test)
  Sigma_inv <- solve(Sigma)

  w_hat <- strategy_weights(
    mu = mu_hat, Sigma = solve(Sigma_w_inv), Sigma_inv = Sigma_w_inv,
    Sigma_sr = Sigma_hat, T_window = nrow(R_train), gammas = gammas,
    tangency_normalization = tangency_normalization
  )
  w_oracle <- strategy_weights(
    mu = mu, Sigma = Sigma, Sigma_inv = Sigma_inv,
    Sigma_sr = Sigma, T_window = nrow(R_test), gammas = gammas,
    tangency_normalization = tangency_normalization,
    ls282_split = c(0.5, 0.5)  # as in the published results, see README
  )

  sr_real   <- vapply(w_hat, realized_sharpe, numeric(1), R = R_test)
  sr_oracle <- vapply(w_oracle, realized_sharpe, numeric(1), R = R_test)
  sr_oracle["tan"] <- max_sharpe(mu, Sigma_inv)

  cor_train <- cor(R_train)
  cor_test  <- cor(R_test)

  c(
    forecast_errors(mu_hat, Sigma_hat_inv, mu, Sigma),
    setNames(sr_real,             paste0("sr_real_",   names(sr_real))),
    setNames(sr_oracle,           paste0("sr_oracle_", names(sr_oracle))),
    setNames(sr_oracle - sr_real, paste0("sr_gap_",    names(sr_real))),
    train_mu   = mean(mu_hat),
    train_vola = mean(matrixStats::colSds(R_train)),
    train_cor  = mean(cor_train[lower.tri(cor_train)]),
    test_mu    = mean(mu),
    test_vola  = mean(matrixStats::colSds(R_test)),
    test_cor   = mean(cor_test[lower.tri(cor_test)])
  )
}

#' Evaluate all rolling training/test splits of a return matrix.
#'
#' @param R matrix of monthly excess returns (rows = months, named columns)
#' @param dates optional vector of row dates; if given, the start date of each
#'   test window is returned in column `date`
#' @return tibble with one row per window (`block`)
rolling_windows <- function(R, train_len = 60, test_len = 36, step = 1,
                            ridge_alpha = 0.20, gammas = c(1, 3, 5),
                            tangency_normalization = "full_investment",
                            dates = NULL, progress = TRUE) {
  R <- as.matrix(R)
  starts <- seq(1, nrow(R) - (train_len + test_len) + 1, by = step)

  if (progress) pb <- txtProgressBar(min = 0, max = length(starts), style = 3)
  out <- vector("list", length(starts))
  for (b in seq_along(starts)) {
    s <- starts[b]
    idx_train <- s:(s + train_len - 1)
    idx_test  <- (s + train_len):(s + train_len + test_len - 1)
    out[[b]] <- evaluate_window(R[idx_train, , drop = FALSE],
                                R[idx_test, , drop = FALSE],
                                ridge_alpha = ridge_alpha, gammas = gammas,
                                tangency_normalization = tangency_normalization)
    if (progress && b %% 500 == 0) setTxtProgressBar(pb, b)
  }
  if (progress) { setTxtProgressBar(pb, length(starts)); close(pb) }

  res <- as_tibble(do.call(rbind, out))
  res <- add_column(res, block = seq_along(starts), .before = 1)
  if (!is.null(dates)) {
    res <- add_column(res, date = dates[starts + train_len], .after = "block")
  }
  res
}

#' Total error T-RAFE, Eq. (22), for every strategy and covariance restriction.
#'
#' Adds columns `trafe_<variant>_<strategy>` = RAFE-variant +
#' SR*_strategy x matching C-RAFE-variant.
add_total_errors <- function(df, strategy_ids, variants) {
  for (s in strategy_ids) {
    for (k in seq_len(nrow(variants))) {
      df[[paste0("trafe_", variants$id[k], "_", s)]] <-
        df[[variants$rafe_col[k]]] +
        df[[paste0("sr_oracle_", s)]] * df[[variants$crafe_col[k]]]
    }
  }
  df
}
