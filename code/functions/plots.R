# ==============================================================================
# functions/plots.R
# Building blocks for Figures 1-4.
# ==============================================================================

recession_layer <- function(recessions) {
  geom_rect(data = recessions,
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "grey50", alpha = 0.5)
}

#' Figure 1: boxplots of Sharpe-ratio gaps by strategy.
plot_gap_boxplots <- function(df, strategies) {
  df %>%
    select(all_of(paste0("sr_gap_", strategies$id))) %>%
    pivot_longer(everything(), names_to = "strategy", values_to = "sr_gap",
                 names_prefix = "sr_gap_") %>%
    mutate(strategy = factor(strategy, levels = strategies$id,
                             labels = strategies$label)) %>%
    ggplot(aes(x = strategy, y = sr_gap)) +
    geom_boxplot() +
    labs(x = "Strategy", y = "Sharpe Ratio Gap") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

#' Figure 2, panels A-C: training vs. test moments (lines, left axis) and their
#' difference (bars, right axis).
#'
#' @param moment one of "mu", "vola", "cor" (columns train_<moment>, test_<moment>)
plot_train_test_moment <- function(df, moment, recessions, show_x = FALSE,
                                   bar_width_days = 27) {
  y_label <- c(mu = "Realized Return", vola = "Volatility",
               cor = "Correlation")[[moment]]

  base <- tibble(
    date  = df$date,
    train = df[[paste0("train_", moment)]],
    test  = df[[paste0("test_",  moment)]],
    gap   = train - test
  )

  # Map the gap onto the level axis: y_left = offset + scale * gap
  lev_range   <- range(c(base$train, base$test))
  offset      <- mean(lev_range)
  max_abs_gap <- max(abs(base$gap))
  if (!is.finite(max_abs_gap) || max_abs_gap == 0) max_abs_gap <- 1
  scale <- diff(lev_range) / (2 * max_abs_gap)

  lines <- base %>%
    select(date, Training = train, Test = test) %>%
    pivot_longer(-date, names_to = "series", values_to = "value")

  bars <- base %>%
    mutate(y1   = offset + scale * gap,
           xmin = date - bar_width_days / 2,
           xmax = date + bar_width_days / 2,
           ymin = pmin(offset, y1),
           ymax = pmax(offset, y1),
           sign = if_else(gap >= 0, "Training ≥ Test", "Training < Test"))

  line_cols <- wesanderson::wes_palette("Chevalier1", n = 5, type = "continuous")[1:2]
  bar_cols  <- wesanderson::wes_palette("Zissou1", n = 5, type = "continuous")[c(5, 1)]

  p <- ggplot() +
    recession_layer(recessions) +
    geom_rect(data = bars,
              aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = sign),
              alpha = 0.55, colour = NA) +
    geom_hline(yintercept = offset, linewidth = 0.25, colour = "grey30") +
    geom_line(data = lines, aes(x = date, y = value, colour = series),
              linewidth = 0.8) +
    scale_colour_manual(name = "Dataset",
                        values = c(Test = line_cols[1], Training = line_cols[2])) +
    scale_fill_manual(name = "Sign",
                      values = scales::alpha(c("Training < Test" = bar_cols[1],
                                               "Training ≥ Test" = bar_cols[2]),
                                             0.6)) +
    scale_y_continuous(name = y_label,
                       sec.axis = sec_axis(~ (. - offset) / scale,
                                           name = "Gap (Train − Test)")) +
    labs(x = if (show_x) "Date" else NULL) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())

  if (!show_x) {
    p <- p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
  }
  p
}

#' Figure 2, panel D: RAFE or C-RAFE variants over time.
plot_error_series <- function(df, family = c("rafe", "crafe"), recessions,
                              show_x = TRUE) {
  family <- match.arg(family)
  cols <- c(none = family, cc05 = paste0(family, "_cc05"),
            cc0 = paste0(family, "_cc0"), cv = paste0(family, "_cv"))
  labels <- c(none = "None", cc05 = "CC0.5", cc0 = "CC0", cv = "CV")

  long <- df %>%
    select(date, all_of(unname(cols))) %>%
    pivot_longer(-date, names_to = "column", values_to = "value") %>%
    mutate(restriction = factor(labels[match(column, cols)],
                                levels = c("None", "CC0", "CC0.5", "CV")))

  pal <- wesanderson::wes_palette("GrandBudapest1", n = 4, type = "continuous")

  p <- ggplot(long, aes(x = date, y = value, colour = restriction)) +
    recession_layer(recessions) +
    geom_hline(yintercept = 0, linewidth = 0.25, colour = "grey30") +
    geom_line(alpha = 0.95, linewidth = 0.8) +
    scale_colour_manual(name = "Cov-Restrictions",
                        values = c(None = pal[3], CC0 = pal[2],
                                   CC0.5 = pal[4], CV = pal[1])) +
    scale_y_continuous(name = if (family == "rafe") "RAFE" else "C-RAFE",
                       limits = c(0, NA)) +
    labs(x = if (show_x) "Date" else NULL) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())

  if (!show_x) {
    p <- p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
  }
  p
}

#' Figure 3: histograms of training-minus-test differences in average
#' volatility and correlation, empirical vs. simulated.
plot_moment_difference_histograms <- function(empirical, simulated) {
  prep <- function(df, label) {
    tibble(dataset     = label,
           Volatility  = df$train_vola - df$test_vola,
           Correlation = df$train_cor - df$test_cor) %>%
      pivot_longer(-dataset, names_to = "measure", values_to = "value")
  }

  diffs <- bind_rows(prep(empirical, "Empirical"), prep(simulated, "Simulated")) %>%
    group_by(dataset, measure) %>%
    mutate(weight = 1 / n()) %>%
    ungroup() %>%
    mutate(measure = factor(measure, levels = c("Volatility", "Correlation")))

  pal <- wesanderson::wes_palette("GrandBudapest1", 2, type = "discrete")

  ggplot(diffs, aes(x = value, y = after_stat(count), weight = weight)) +
    geom_histogram(data = filter(diffs, dataset == "Empirical"),
                   aes(fill = "Empirical"), bins = 60, alpha = 1,
                   colour = "white", linewidth = 0.2) +
    geom_histogram(data = filter(diffs, dataset == "Simulated"),
                   aes(fill = "Simulated"), bins = 60, alpha = 0.3,
                   colour = "white", linewidth = 0.2) +
    facet_grid(cols = vars(measure), scales = "free_x") +
    scale_fill_manual(name = "Dataset",
                      values = c(Empirical = pal[1], Simulated = pal[2])) +
    scale_y_continuous(labels = scales::percent) +
    labs(x = "Differences in Averages", y = "Percent") +
    theme(legend.position = "bottom")
}

#' Figure 4: decomposition of the tangency portfolio's T-RAFE into RAFE and
#' SR* x C-RAFE, together with the realized Sharpe-ratio gap.
plot_trafe_decomposition <- function(df, recessions) {
  levels_ord <- c("RAFE", "SR* x C-RAFE", "T-RAFE", "SR-Gap")
  cols <- wesanderson::wes_palette("GrandBudapest1", n = 6, type = "continuous")[c(2, 3, 4, 1)]
  names(cols) <- levels_ord
  cols["SR-Gap"] <- colorspace::darken(cols["SR-Gap"], amount = 0.65)

  base <- tibble(
    date     = df$date,
    RAFE     = df$rafe,
    cov_term = df$sr_oracle_tan * df$crafe,
    trafe    = df$rafe + df$sr_oracle_tan * df$crafe,
    gap      = df$sr_gap_tan
  )

  # One shared legend (drawn with the bottom panel): areas for the two error
  # components, lines for T-RAFE and the Sharpe-ratio gap
  colour_scale <- scale_colour_manual(
    name = NULL, aesthetics = c("colour", "fill"), values = cols,
    breaks = levels_ord, limits = levels_ord,
    guide = guide_legend(nrow = 1, override.aes = list(alpha = c(0.5, 0.5, 1, 1)))
  )

  top <- ggplot(base, aes(x = date)) +
    recession_layer(recessions) +
    geom_hline(yintercept = 0, linewidth = 0.25, colour = "grey35") +
    geom_ribbon(aes(ymin = 0, ymax = cov_term, fill = "SR* x C-RAFE",
                    colour = "SR* x C-RAFE"), alpha = 0.5, linewidth = 0.8) +
    geom_line(aes(y = trafe, colour = "T-RAFE"), linewidth = 0.9) +
    geom_line(aes(y = gap, colour = "SR-Gap"), linewidth = 1) +
    colour_scale +
    scale_x_date(breaks = NULL, labels = NULL) +
    labs(x = NULL, y = NULL) +
    theme(legend.position = "none")

  bottom <- ggplot(base, aes(x = date)) +
    recession_layer(recessions) +
    # zero-height placeholders so that the legend lists all four components
    geom_ribbon(aes(ymin = 0, ymax = 0, fill = "SR* x C-RAFE",
                    colour = "SR* x C-RAFE"), alpha = 0.5, linewidth = 0.8) +
    geom_line(aes(y = 0, colour = "T-RAFE"), alpha = 0) +
    geom_hline(yintercept = 0, linewidth = 0.25, colour = "grey35") +
    geom_ribbon(aes(ymin = 0, ymax = RAFE, fill = "RAFE", colour = "RAFE"),
                alpha = 0.5, linewidth = 0.8) +
    geom_line(aes(y = gap, colour = "SR-Gap"), linewidth = 1) +
    colour_scale +
    labs(x = "Date", y = NULL) +
    theme(legend.position = "bottom")

  top / bottom
}
