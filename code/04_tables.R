# ==============================================================================
# 04_tables.R
# Tables 1-5 and appendix Tables A1-A2.
#
# Input:  output/results/{simulated,empirical}_windows.rds
# Output: output/tables/*.csv (full precision) and *.tex (as rounded in the paper)
# ==============================================================================

source(file.path("code", "00_setup.R"))

simulated <- readRDS(files$simulated) %>% add_total_errors(strategies$id, variants)
empirical <- readRDS(files$empirical) %>% add_total_errors(strategies$id, variants)

# ---- Table 1: Sharpe-ratio gap bound (simulation) ----------------------------

log_msg("Table 1")
bound_summary(simulated, strategies, variants) %>%
  write_bound_table("table_1_sharpe_gap_bound_sim")

# ---- Tables 2 and 3: metrics vs. Sharpe-ratio gaps (simulation) ----------------

log_msg("Tables 2 and 3")
cor_rafe_sim  <- gap_metric_correlations(simulated, strategies, variants)
cor_trafe_sim <- gap_metric_correlations(simulated, strategies, variants, total = TRUE)

write_correlation_table(cor_rafe_sim, "table_2_rafe_vs_gap_sim", strategies,
                        n = nrow(simulated), r2_type = config$r2_type$simulation)
write_correlation_table(cor_rafe_sim, "table_3_trafe_minus_rafe_sim", strategies,
                        n = nrow(simulated), r2_type = config$r2_type$simulation,
                        cor_trafe = cor_trafe_sim)

# ---- Tables 4 and 5: metrics vs. Sharpe-ratio gaps (empirical) -----------------

log_msg("Tables 4 and 5")
cor_rafe_emp  <- gap_metric_correlations(empirical, strategies, variants)
cor_trafe_emp <- gap_metric_correlations(empirical, strategies, variants, total = TRUE)

write_correlation_table(cor_rafe_emp, "table_4_rafe_vs_gap_emp", strategies,
                        n = nrow(empirical), r2_type = config$r2_type$empirical)
write_correlation_table(cor_rafe_emp, "table_5_trafe_minus_rafe_emp", strategies,
                        n = nrow(empirical), r2_type = config$r2_type$empirical,
                        cor_trafe = cor_trafe_emp)

# ---- Table A1: correlations between Sharpe-ratio gaps (simulation) -------------

log_msg("Table A1")
gap_correlation_matrix(simulated, strategies) %>%
  write_matrix_table("table_A1_gap_correlations_sim",
                     col_labels = strategies$label)

# ---- Table A2: correlations between error metrics (simulation) -----------------

log_msg("Table A2")
tab_a2 <- error_correlation_matrix(simulated, strategies, variants)
rbind(tab_a2$matrix, `C-RAFE (matching cov.)` = tab_a2$crafe) %>%
  write_matrix_table("table_A2_error_correlations_sim")

log_msg("Tables written to ", paths$tables)
