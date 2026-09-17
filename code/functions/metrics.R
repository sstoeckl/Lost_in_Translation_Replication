# ==============================================================================
# functions/metrics.R
# Forecast-accuracy metrics of Section 3.3: RAFE and its restricted variants,
# the covariance error C-RAFE, and realized / perfect-foresight Sharpe ratios.
# ==============================================================================

#' Inverse of a symmetric positive-definite matrix via its Cholesky factor.
inv_mat <- function(Sigma) {
  chol2inv(chol(Sigma))
}

#' Covariance matrix with the variances of `Sigma` and constant correlation `rho`,
#' Eq. (17).
const_corr_cov <- function(Sigma, rho) {
  sd_vec <- sqrt(diag(Sigma))
  R <- matrix(rho, ncol = length(sd_vec), nrow = length(sd_vec))
  diag(R) <- 1
  D <- diag(sd_vec)
  D %*% R %*% D
}

#' Risk-adjusted forecast error sqrt(e' W e) for a weighting matrix W.
risk_adjusted_error <- function(e, W) {
  sqrt(drop(t(e) %*% W %*% e))
}

#' Covariance error C-RAFE, Eq. (21): || Sigma^{1/2} Sigma_hat^{-1} Sigma^{1/2} - I ||_2
crafe <- function(Sigma_hat_inv, Sigma) {
  eig <- eigen(Sigma)
  Sigma_sqrt <- eig$vectors %*% diag(sqrt(eig$values)) %*% t(eig$vectors)
  A <- Sigma_sqrt %*% Sigma_hat_inv %*% Sigma_sqrt
  norm(A - diag(ncol(Sigma)), type = "2")
}

#' All mean-error (RAFE) and covariance-error (C-RAFE) variants, Eqs. (16)-(21).
#'
#' @param mu_hat        forecast (training-window) mean vector
#' @param Sigma_hat_inv inverse of the forecast (training-window) covariance
#' @param mu            realized (test-window) mean vector
#' @param Sigma         realized (test-window) covariance
forecast_errors <- function(mu_hat, Sigma_hat_inv, mu, Sigma) {
  e <- mu_hat - mu
  N <- length(e)

  Sigma_cc05_inv <- inv_mat(const_corr_cov(Sigma, 0.5))
  Sigma_cc0_inv  <- inv_mat(const_corr_cov(Sigma, 0))
  s2_avg <- mean(diag(Sigma))

  c(
    rafe       = risk_adjusted_error(e, solve(Sigma)),
    rafe_cc05  = risk_adjusted_error(e, Sigma_cc05_inv),
    rafe_cc0   = risk_adjusted_error(e, Sigma_cc0_inv),
    rafe_cv    = sqrt(sum(e^2) / s2_avg),
    rmse       = sqrt(sum(e^2)),
    crafe      = crafe(Sigma_hat_inv, Sigma),
    crafe_cc05 = crafe(Sigma_hat_inv, solve(Sigma_cc05_inv)),
    crafe_cc0  = crafe(Sigma_hat_inv, solve(Sigma_cc0_inv)),
    crafe_cv   = crafe(Sigma_hat_inv, diag(s2_avg, N)),
    crafe_i    = crafe(Sigma_hat_inv, diag(1, N))
  )
}

#' Sample Sharpe ratio of the portfolio with weights `w` on return matrix `R`.
realized_sharpe <- function(w, R) {
  r <- R %*% w
  mean(r) / sd(r)
}

#' Maximum (tangency) Sharpe ratio sqrt(mu' Sigma^{-1} mu).
max_sharpe <- function(mu, Sigma_inv) {
  sqrt(drop(t(mu) %*% Sigma_inv %*% mu))
}
