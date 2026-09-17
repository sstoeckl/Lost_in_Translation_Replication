# ==============================================================================
# 05_figures.R
# Figures 1-4.
#
# Input:  output/results/{simulated,empirical}_windows.rds
# Output: output/figures/*.pdf
# ==============================================================================

source(file.path("code", "00_setup.R"))

simulated <- readRDS(files$simulated)
empirical <- readRDS(files$empirical)

save_figure <- function(plot, name, width, height) {
  ggsave(file.path(paths$figures, paste0(name, ".pdf")), plot,
         width = width, height = height, units = "cm", device = cairo_pdf)
}

# ---- Figure 1: Sharpe-ratio gaps by strategy (simulation) ----------------------

log_msg("Figure 1")
save_figure(plot_gap_boxplots(simulated, strategies),
            "figure_1_sharpe_gap_boxplots_sim", width = 20, height = 12)

# ---- Figure 2: moments and error metrics over time (empirical) -----------------

log_msg("Figure 2")
mean_cor <- mean(c(mean(empirical$train_cor), mean(empirical$test_cor)))

figure_2 <-
  plot_train_test_moment(empirical, "mu", recessions) /
  plot_train_test_moment(empirical, "vola", recessions) /
  (plot_train_test_moment(empirical, "cor", recessions) +
     geom_hline(yintercept = mean_cor, linewidth = 0.25, colour = "red",
                linetype = "dashed")) /
  plot_error_series(empirical, "rafe", recessions, show_x = FALSE) /
  plot_error_series(empirical, "crafe", recessions, show_x = TRUE) +
  plot_layout(guides = "collect") &
  guides(colour = guide_legend(nrow = 2, byrow = TRUE),
         fill   = guide_legend(nrow = 2, byrow = TRUE)) &
  theme(legend.position = "bottom", legend.box = "horizontal")

save_figure(figure_2, "figure_2_moments_and_errors_over_time_emp",
            width = 20, height = 24)

# ---- Figure 3: training-minus-test moment differences --------------------------

log_msg("Figure 3")
save_figure(plot_moment_difference_histograms(empirical, simulated),
            "figure_3_moment_difference_histograms", width = 20, height = 7)

# ---- Figure 4: T-RAFE decomposition for the tangency portfolio (empirical) -----

log_msg("Figure 4")
save_figure(plot_trafe_decomposition(empirical, recessions),
            "figure_4_trafe_decomposition_emp", width = 20, height = 12)

log_msg("Figures written to ", paths$figures)
