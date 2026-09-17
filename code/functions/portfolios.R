# ==============================================================================
# functions/portfolios.R
# Portfolio weights of the 13 strategies in Section 3.2 of the paper.
# All weight vectors are plain numeric vectors in the column order of the inputs.
# ==============================================================================

# ---- Covariance inverse used for portfolio construction ------------------------

#' Inverse of a shrunk covariance matrix.
#'
#' Convex combination of the sample covariance and its diagonal,
#' (1 - alpha) * S + alpha * diag(S). A small ridge is added if the result is
#' still ill-conditioned.
ridge_inverse <- function(R, alpha = 0.20) {
  S <- cov(R)
  D <- diag(diag(S))
  S_shrunk <- (1 - alpha) * S + alpha * D

  eig_vals <- eigen(S_shrunk, symmetric = TRUE, only.values = TRUE)$values
  if (min(eig_vals) < 1e-6) {
    eps <- abs(min(eig_vals)) + 1e-4
    S_shrunk <- S_shrunk + diag(eps, ncol(S_shrunk))
  }
  solve(S_shrunk)
}

# ---- (i) Mean-variance benchmarks --------------------------------------------

#' Tangency portfolio, Eq. (5): weights proportional to Sigma^{-1} mu.
#'
#' @param normalization
#'   "full_investment": w / (1' Sigma^{-1} mu), weights sum to one as in Eq. (5).
#'     If 1' Sigma^{-1} mu < 0 this reverses the direction of the portfolio.
#'   "expected_return": w / (mu' Sigma^{-1} mu), expected excess return of one;
#'     always the maximum-Sharpe direction, but leveraged (weights typically sum
#'     to 10-60 for the 12 industry portfolios).
tangency_weights <- function(mu, Sigma_inv,
                             normalization = c("full_investment", "expected_return")) {
  normalization <- match.arg(normalization)
  w <- Sigma_inv %*% mu
  switch(normalization,
         full_investment = as.vector(w) / sum(w),
         expected_return = as.vector(w) / drop(t(mu) %*% Sigma_inv %*% mu))
}

#' Quadratic-utility portfolio with full-investment constraint, Eq. (7).
quad_utility_weights <- function(mu, Sigma_inv, gamma = 1) {
  stopifnot(length(mu) == nrow(Sigma_inv), gamma > 0)
  ones <- as.matrix(rep(1, nrow(Sigma_inv)))
  A <- drop(t(ones) %*% Sigma_inv %*% ones)
  B <- drop(t(ones) %*% Sigma_inv %*% as.matrix(mu))
  w_gmv <- Sigma_inv %*% ones / A
  tilt  <- (1 / gamma) * Sigma_inv %*% (as.matrix(mu) - (B / A) * ones)
  as.vector(w_gmv + tilt)
}

# ---- (ii) Mean-variance extensions -------------------------------------------

#' Kan & Zhou (2007) two-fund rule, Eq. (8).
kan_zhou_weights <- function(w_tan, w_gmv, sr_hat, T_window) {
  N <- length(w_tan)
  delta <- min(max((N + 2) / (T_window * sr_hat^2), 0), 1)
  as.vector(delta * w_gmv + (1 - delta) * w_tan)
}

#' Tu & Zhou (2011) three-fund rule, Eq. (9).
tu_zhou_weights <- function(w_gmv, w_tan, sr_hat, T_window) {
  N <- length(w_gmv)
  w_ew <- rep(1 / N, N)
  theta <- sr_hat^2
  c1    <- (N + 2) / T_window
  alpha <- min(max(c1 / theta, 0), 1)        # weight on GMV
  gamma <- min(max(c1 / (1 + theta), 0), 1)  # weight on 1/N
  beta  <- max(0, 1 - alpha - gamma)         # weight on tangency
  as.vector(alpha * w_gmv + beta * w_tan + gamma * w_ew)
}

# ---- (iii) Diversification rules ---------------------------------------------

#' Global minimum-variance portfolio, Eq. (10).
min_variance_weights <- function(Sigma_inv) {
  ones <- as.matrix(rep(1, nrow(Sigma_inv)))
  w <- Sigma_inv %*% ones
  as.vector(w) / drop(t(ones) %*% Sigma_inv %*% ones)
}

#' Equal-volatility portfolio, Eq. (11): weights proportional to 1/sqrt(diag(M)).
#' NOTE: the published results pass the *inverse* covariance matrix as `M`
#' (see README, "Implementation notes").
equal_vol_weights <- function(M) {
  stopifnot(nrow(M) == ncol(M))
  w <- 1 / sqrt(diag(M))
  as.vector(w / sum(w))
}

#' Maximum-diversification portfolio, Eq. (12).
max_div_weights <- function(Sigma_inv, Sigma) {
  ones <- as.matrix(rep(1, nrow(Sigma_inv)))
  w <- Sigma_inv %*% as.matrix(sqrt(diag(Sigma)))
  as.vector(w / drop(t(ones) %*% w))
}

#' Minimum-correlation portfolio, Eq. (13).
min_corr_weights <- function(Sigma) {
  C_inv <- solve(cov2cor(Sigma))
  ones  <- as.matrix(rep(1, nrow(C_inv)))
  w <- C_inv %*% ones
  as.vector(w / drop(t(ones) %*% w))
}

# ---- (iv) Return-sorted long-short portfolios --------------------------------

#' Long-short portfolio sorted on expected returns, Eq. (14).
#'
#' `split` gives the fractions of assets in the long (/neutral) /short legs,
#' e.g. c(0.5, 0.5) or c(0.2, 0.6, 0.2). Group sizes are rounded to integers;
#' rounding residuals are assigned to the largest groups first.
long_short_weights <- function(mu, split = c(0.5, 0.5)) {
  stopifnot(length(split) %in% c(2, 3), !is.null(names(mu)))
  N <- length(mu)
  split <- split / sum(split)

  sizes <- round(split * N)
  size_diff <- N - sum(sizes)
  if (size_diff != 0) {
    adjust_order <- order(split, decreasing = TRUE)
    for (i in seq_len(abs(size_diff))) {
      j <- adjust_order[(i - 1) %% length(split) + 1]
      sizes[j] <- sizes[j] + sign(size_diff)
    }
  }

  sorted_names <- names(mu)[order(mu, decreasing = TRUE)]
  bounds <- c(0, cumsum(sizes))
  signs  <- if (length(split) == 2) c(1, -1) else c(1, 0, -1)

  w <- setNames(rep(0, N), names(mu))
  for (g in seq_along(split)) {
    members <- sorted_names[(bounds[g] + 1):bounds[g + 1]]
    if (signs[g] != 0 && length(members) > 0) {
      w[members] <- signs[g] / length(members)
    }
  }
  unname(w)
}

# ---- All strategies at once --------------------------------------------------

#' Weights of all 13 strategies for one set of moment inputs.
#'
#' @param mu        expected-return vector (named)
#' @param Sigma     covariance matrix used for Max. Div. and Min. Corr.
#' @param Sigma_inv inverse covariance used for weights
#' @param Sigma_sr  covariance used for the estimated tangency Sharpe ratio that
#'                  drives the Kan-Zhou and Tu-Zhou mixing coefficients
#' @param T_window  sample length entering the Kan-Zhou / Tu-Zhou rules
#' @param tangency_normalization see `tangency_weights()`; the tangency weights
#'   also enter the Kan-Zhou and Tu-Zhou rules
#' @param ls282_split split used for the "2-8-2" long-short portfolio
#' @return named list of weight vectors
strategy_weights <- function(mu, Sigma, Sigma_inv, Sigma_sr, T_window,
                             gammas = c(1, 3, 5),
                             tangency_normalization = "full_investment",
                             ls282_split = c(0.2, 0.6, 0.2)) {
  w_tan <- tangency_weights(mu, Sigma_inv, normalization = tangency_normalization)
  w_gmv <- min_variance_weights(Sigma_inv)
  sr_hat <- as.numeric(crossprod(mu, w_tan) /
                         sqrt(t(w_tan) %*% Sigma_sr %*% w_tan))

  w_qu <- setNames(
    lapply(gammas, function(g) quad_utility_weights(mu, Sigma_inv, gamma = g)),
    paste0("qu", gammas)
  )

  c(
    list(tan = w_tan),
    w_qu,
    list(
      kz    = kan_zhou_weights(w_tan, w_gmv, sr_hat, T_window = T_window),
      tz    = tu_zhou_weights(w_gmv, w_tan, sr_hat, T_window = T_window),
      gmv   = w_gmv,
      ev    = equal_vol_weights(Sigma_inv),
      md    = max_div_weights(Sigma_inv, Sigma),
      mc    = min_corr_weights(Sigma),
      ls606 = long_short_weights(mu, split = c(0.5, 0.5)),
      ls363 = long_short_weights(mu, split = c(0.3, 0.4, 0.3)),
      ls282 = long_short_weights(mu, split = ls282_split)
    )
  )
}
