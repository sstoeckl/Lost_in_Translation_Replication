# ==============================================================================
# functions/data.R
# Loading Kenneth French data (FFdownload format) and building excess returns.
# ==============================================================================

#' Load an `FFdata` object from an .RData file created by FFdownload.
load_ffdata <- function(file) {
  env <- new.env()
  load(file, envir = env)
  if (!exists("FFdata", envir = env)) stop("No object `FFdata` in ", file)
  env$FFdata
}

#' Download the two required data sets with FFdownload (tibble format).
download_ffdata <- function() {
  if (!requireNamespace("FFdownload", quietly = TRUE)) {
    stop("Package FFdownload is required: install.packages(\"FFdownload\")")
  }
  tmp_dir  <- tempfile("ffdownload_")
  dir.create(tmp_dir)
  out_file <- file.path(tmp_dir, "FFdata.RData")
  FFdownload::FFdownload(
    output_file   = out_file,
    tempd         = tmp_dir,
    exclude_daily = TRUE,
    download      = TRUE,
    inputlist     = c("12_Industry_Portfolios", "F-F_Research_Data_Factors"),
    format        = "tbl"
  )
  load_ffdata(out_file)
}

#' Monthly excess returns of the 12 Fama-French industry portfolios.
#'
#' Value-weighted industry returns minus the risk-free rate, both converted
#' from percent to decimals, restricted to [start_date, end_date].
#'
#' @param industries tibble with column `date` (yearmon) and one column per industry
#' @param factors    tibble with columns `date` (yearmon) and `RF`
#' @return list with `returns` (numeric matrix, named columns) and `dates` (Date)
build_excess_returns <- function(industries, factors, start_date, end_date) {
  in_sample <- function(d) {
    d <- zoo::as.Date(zoo::as.yearmon(d))
    d >= start_date & d <= end_date
  }

  rf <- factors %>%
    filter(in_sample(date)) %>%
    transmute(date, RF = RF / 100)

  wide <- industries %>%
    filter(in_sample(date)) %>%
    mutate(across(-date, ~ .x / 100)) %>%
    pivot_longer(-date, names_to = "industry", values_to = "return") %>%
    left_join(rf, by = "date") %>%
    mutate(excess_return = return - RF) %>%
    select(date, industry, excess_return) %>%
    pivot_wider(names_from = industry, values_from = excess_return) %>%
    arrange(date)

  returns <- as.matrix(select(wide, -date))
  if (anyNA(returns)) stop("Missing values in excess returns.")

  list(returns = returns, dates = zoo::as.Date(zoo::as.yearmon(wide$date)))
}
