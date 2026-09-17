# ==============================================================================
# 01_data.R
# Monthly excess returns of the Fama-French 12 industry portfolios, 1964-2023
# (Section 4.1), downloaded from Kenneth French's data library.
#
# NOTE: Kenneth French's data library revises historical returns. The published
# results use data retrieved in April 2025; with later vintages, individual
# numbers can differ slightly (see README).
#
# Output: data/ff_data.rds (downloaded data, with retrieval date)
#         output/results/excess_returns.rds
# ==============================================================================

source(file.path("code", "00_setup.R"))

if (!file.exists(files$ff_data) || config$refresh_data) {
  log_msg("Downloading data from Kenneth French's data library")
  ff <- download_ffdata()
  saveRDS(list(
    industries = ff$x_12_Industry_Portfolios$monthly$average_value_weighted_returns,
    factors    = ff$`x_F-F_Research_Data_Factors`$monthly$Temp2,
    retrieved  = Sys.Date()
  ), files$ff_data)
}

ff_data <- readRDS(files$ff_data)
log_msg("Using data retrieved on ", format(ff_data$retrieved))

excess_returns <- build_excess_returns(
  industries = ff_data$industries,
  factors    = ff_data$factors,
  start_date = config$start_date,
  end_date   = config$end_date
)

stopifnot(
  ncol(excess_returns$returns) == 12,
  nrow(excess_returns$returns) == 720,
  min(excess_returns$dates) == config$start_date
)

saveRDS(excess_returns, files$excess_returns)
log_msg("Excess returns: ", nrow(excess_returns$returns), " months x ",
        ncol(excess_returns$returns), " industries")
