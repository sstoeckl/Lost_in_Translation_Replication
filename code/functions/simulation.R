# ==============================================================================
# functions/simulation.R
# Monte Carlo returns for Section 4.2.
# ==============================================================================

#' Draw `n` multivariate normal return vectors whose sample mean and sample
#' covariance equal `mu` and `Sigma` exactly (standardization + Cholesky
#' factorization).
simulate_returns <- function(n, mu, Sigma, seed) {
  set.seed(seed)
  draws <- MASS::mvrnorm(n, mu = mu, Sigma = Sigma)
  centered <- scale(draws, center = TRUE, scale = FALSE)
  chol_sample <- chol(cov(centered))
  chol_target <- chol(Sigma)
  out <- centered %*% solve(chol_sample) %*% chol_target +
    matrix(mu, ncol = length(mu), nrow = n, byrow = TRUE)
  attr(out, "scaled:center") <- NULL
  out
}
