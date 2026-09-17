# ==============================================================================
# 00_setup.R
# Lost in Translation? Risk-Adjusting RMSE for Economic Forecast Performance
# Salcher, Stöckl & Hanke (2026), Journal of Forecasting, doi:10.1002/for.70134
#
# Packages, configuration, paths and function library. Sourced by every script.
# Run all scripts from the project root (the folder containing `code/`).
# ==============================================================================

if (!exists("project_root")) {
  if (!file.exists(file.path("code", "00_setup.R"))) {
    stop("Please set the working directory to the project root before running.")
  }
  project_root <- normalizePath(".", winslash = "/")
}

# ---- Packages ----------------------------------------------------------------

required_packages <- c(
  "dplyr", "tidyr", "purrr", "readr", "stringr", "forcats", "tibble",
  "ggplot2", "patchwork", "scales", "wesanderson", "colorspace",
  "MASS", "matrixStats", "zoo", "knitr", "FFdownload"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Missing packages: ", paste(missing_packages, collapse = ", "),
       "\nInstall with: install.packages(c(\"",
       paste(missing_packages, collapse = "\", \""), "\"))")
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(forcats)
  library(tibble)
  library(ggplot2)
  library(patchwork)
})

# ---- Configuration -----------------------------------------------------------

config <- list(
  # Data are downloaded from Kenneth French's data library with FFdownload.
  # Set to TRUE to download again although data/ff_data.rds exists.
  refresh_data = FALSE,

  # Sample of monthly excess returns (Section 4.1)
  start_date = as.Date("1964-01-01"),
  end_date   = as.Date("2023-12-31"),

  # Training (estimation) and test (evaluation) windows in months (Section 4.1)
  train_len = 60,
  test_len  = 36,
  step      = 1,

  # Ridge shrinkage intensity for the covariance inverse used in portfolio
  # weights (see README, "Implementation notes")
  ridge_alpha = 0.20,

  # Monte Carlo simulation (Section 4.2)
  n_sim    = 100000,
  sim_seed = 181092,

  # Risk aversions of the quadratic-utility portfolios with full investment
  gammas = c(1, 3, 5),

  # Normalization of the tangency weights Sigma^{-1} mu (see tangency_weights()
  # and README, "Implementation notes"). The published results use different
  # normalizations for the simulated and the empirical data:
  tangency_normalization = list(
    simulation = "expected_return",  # w / (mu' Sigma^{-1} mu)
    empirical  = "full_investment"   # w / (1' Sigma^{-1} mu), Eq. (5)
  ),

  # R^2 reported in Panel B of Tables 2-5, as in the published tables:
  # adjusted R^2 of sr_gap ~ metric (simulation), squared correlation (empirical)
  r2_type = list(simulation = "adjusted", empirical = "squared_correlation"),

  # Recompute the (slow) simulation even if saved results exist
  force_recompute = FALSE
)

# ---- Paths -------------------------------------------------------------------

paths <- list(
  code      = file.path(project_root, "code"),
  data      = file.path(project_root, "data"),
  output    = file.path(project_root, "output"),
  results   = file.path(project_root, "output", "results"),
  tables    = file.path(project_root, "output", "tables"),
  figures   = file.path(project_root, "output", "figures"),
  published = file.path(project_root, "published_values")
)
for (p in paths[c("data", "results", "tables", "figures")]) {
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

files <- list(
  ff_data        = file.path(paths$data, "ff_data.rds"),
  excess_returns = file.path(paths$results, "excess_returns.rds"),
  empirical  = file.path(paths$results, "empirical_windows.rds"),
  simulated  = file.path(paths$results, "simulated_windows.rds")
)

# ---- Strategies and forecast-accuracy variants ---------------------------------

# The 13 portfolio strategies of Section 3.2, in the column order of the tables
strategies <- tibble(
  id    = c("tan", "qu1", "qu3", "qu5", "kz", "tz",
            "gmv", "ev", "md", "mc", "ls606", "ls363", "ls282"),
  label = c("Tangency", "Quad. Util w/ FI (1)", "Quad. Util w/ FI (3)",
            "Quad. Util w/ FI (5)", "Kan & Zhou", "Tu & Zhou",
            "Global Minimum Variance", "Equal Volatility",
            "Maximum Diversification", "Minimum Correlation",
            "Long-Short 6-0-6", "Long-Short 3-6-3", "Long-Short 2-8-2"),
  group = c("(i)", "(i)", "(i)", "(i)", "(ii)", "(ii)",
            "(iii)", "(iii)", "(iii)", "(iii)", "(iv)", "(iv)", "(iv)")
)

# The nested sequence of covariance restrictions of Section 3.3.
# rafe_col: mean-error column; crafe_col: matching covariance-error column
variants <- tibble(
  id        = c("none", "cc05", "cc0", "cv", "i"),
  label     = c("(none)", "-CC0.5", "-CC0", "-CV", "-I (RMSE)"),
  rafe_col  = c("rafe", "rafe_cc05", "rafe_cc0", "rafe_cv", "rmse"),
  crafe_col = c("crafe", "crafe_cc05", "crafe_cc0", "crafe_cv", "crafe_i")
)

# NBER recession months used for shading in the time-series figures
recessions <- tibble(
  xmin = as.Date(c("1970-01-01", "1973-12-01", "1980-02-01", "1981-08-01",
                   "1990-08-01", "2001-04-01", "2008-01-01", "2020-03-01")),
  xmax = as.Date(c("1970-12-01", "1975-04-01", "1980-08-01", "1982-12-01",
                   "1991-04-01", "2001-12-01", "2009-07-01", "2020-05-01"))
)

# ---- Function library --------------------------------------------------------

for (f in list.files(file.path(paths$code, "functions"), pattern = "\\.R$",
                     full.names = TRUE)) {
  source(f)
}

log_msg <- function(...) {
  message(format(Sys.time(), "[%H:%M:%S] "), ...)
}
