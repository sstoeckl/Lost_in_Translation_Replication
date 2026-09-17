# ==============================================================================
# functions/tables.R
# Computations behind Tables 1-5, A1 and A2, and CSV/LaTeX export.
# ==============================================================================

# ---- Computations ------------------------------------------------------------

#' Correlations between forecast-accuracy metrics and Sharpe-ratio gaps.
#'
#' @param total FALSE: RAFE variants (Tables 2 and 4);
#'              TRUE:  strategy-specific T-RAFE variants (Tables 3 and 5)
#' @return matrix, rows = covariance restrictions, columns = strategies
gap_metric_correlations <- function(df, strategies, variants, total = FALSE) {
  out <- sapply(strategies$id, function(s) {
    sapply(seq_len(nrow(variants)), function(k) {
      metric <- if (total) {
        df[[paste0("trafe_", variants$id[k], "_", s)]]
      } else {
        df[[variants$rafe_col[k]]]
      }
      cor(metric, df[[paste0("sr_gap_", s)]])
    })
  })
  dimnames(out) <- list(variants$label, strategies$id)
  out
}

#' Table 1: tightness of the Sharpe-ratio gap bound, averaged over strategies.
bound_summary <- function(df, strategies, variants) {
  per_strategy <- map_dfr(strategies$id, function(s) {
    map_dfr(seq_len(nrow(variants)), function(k) {
      gap   <- df[[paste0("sr_gap_", s)]]
      rafe  <- df[[variants$rafe_col[k]]]
      trafe <- df[[paste0("trafe_", variants$id[k], "_", s)]]
      tibble(
        variant        = variants$label[k],
        strategy       = s,
        mean_rafe      = mean(rafe, na.rm = TRUE),
        mean_trafe     = mean(trafe, na.rm = TRUE),
        share_rafe     = mean(gap <= rafe, na.rm = TRUE),
        share_trafe    = mean(gap <= trafe, na.rm = TRUE),
        dist_rafe      = mean(gap - rafe, na.rm = TRUE),
        dist_rafe_sd   = sd(gap - rafe, na.rm = TRUE),
        dist_trafe     = mean(gap - trafe, na.rm = TRUE),
        dist_trafe_sd  = sd(gap - trafe, na.rm = TRUE)
      )
    })
  })

  per_strategy %>%
    mutate(variant = factor(variant, levels = variants$label)) %>%
    group_by(variant) %>%
    summarise(across(-strategy, mean), .groups = "drop")
}

#' Table A1: correlations between the Sharpe-ratio gaps of all strategies.
gap_correlation_matrix <- function(df, strategies) {
  gaps <- as.matrix(df[paste0("sr_gap_", strategies$id)])
  out <- cor(gaps)
  dimnames(out) <- list(strategies$id, strategies$id)
  out[upper.tri(out)] <- NA
  out
}

#' Table A2: correlations between RAFE, T-RAFE and C-RAFE variants, pooled over
#' all strategies (T-RAFE is strategy specific).
#'
#' @return list with `matrix` (RAFE and T-RAFE variants, lower triangle) and
#'   `crafe` (correlation of each metric with its matching C-RAFE variant)
error_correlation_matrix <- function(df, strategies, variants) {
  pooled <- map_dfr(strategies$id, function(s) {
    rafe  <- df[variants$rafe_col]
    trafe <- df[paste0("trafe_", variants$id, "_", s)]
    crafe <- df[variants$crafe_col]
    names(rafe)  <- paste0("rafe_",  variants$id)
    names(trafe) <- paste0("trafe_", variants$id)
    names(crafe) <- paste0("crafe_", variants$id)
    bind_cols(rafe, trafe, crafe)
  })

  metric_cols <- c(paste0("rafe_", variants$id), paste0("trafe_", variants$id))
  mat <- cor(pooled[metric_cols])
  mat[upper.tri(mat)] <- NA
  labels <- c(paste("RAFE", variants$label), paste("T-RAFE", variants$label))
  dimnames(mat) <- list(labels, labels)

  crafe_row <- vapply(metric_cols, function(m) {
    cor(pooled[[m]], pooled[[paste0("crafe_", sub("^t?rafe_", "", m))]])
  }, numeric(1))
  names(crafe_row) <- labels

  list(matrix = mat, crafe = crafe_row)
}

# ---- Export ------------------------------------------------------------------

#' Format numbers with fixed decimals; optionally bold selected cells (LaTeX).
fmt_num <- function(x, digits = 3, bold = NULL) {
  out <- ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
  if (!is.null(bold)) out[bold & !is.na(x)] <- paste0("\\textbf{", out[bold & !is.na(x)], "}")
  out
}

#' Bold marker for Tables 2 and 4: highest positive value per column.
bold_column_max <- function(mat) {
  apply(mat, 2, function(col) col == max(col) & col > 0)
}

#' Write a numeric matrix as CSV (full precision) and as a LaTeX tabular.
write_matrix_table <- function(mat, name, digits = 3, bold = NULL,
                               col_labels = colnames(mat)) {
  csv <- as_tibble(mat, rownames = "metric")
  write_csv(csv, file.path(paths$tables, paste0(name, ".csv")))

  body <- matrix(fmt_num(mat, digits, bold), nrow = nrow(mat),
                 dimnames = list(rownames(mat), col_labels))
  tex <- knitr::kable(body, format = "latex", booktabs = TRUE, escape = FALSE,
                      linesep = "", align = "r")
  writeLines(tex, file.path(paths$tables, paste0(name, ".tex")))
  invisible(csv)
}

#' R^2 of a univariate regression implied by a correlation.
#'
#' @param type "squared_correlation" or "adjusted" (adjusted R^2 with n observations)
r_squared <- function(r, n, type = c("squared_correlation", "adjusted")) {
  type <- match.arg(type)
  switch(type,
         squared_correlation = r^2,
         adjusted = 1 - (1 - r^2) * (n - 1) / (n - 2))
}

#' Two-panel table: correlations (Panel A) and R^2 (Panel B).
#'
#' If `cor_trafe` is given, the inputs are RAFE and T-RAFE correlations and the
#' table reports T-RAFE minus RAFE (Tables 3 and 5); bold marks improvements.
#' Otherwise bold marks the highest positive value per strategy (Tables 2 and 4).
write_correlation_table <- function(cor_rafe, name, strategies, n,
                                    r2_type = "squared_correlation",
                                    cor_trafe = NULL) {
  if (is.null(cor_trafe)) {
    panel_a <- cor_rafe
    panel_b <- r_squared(cor_rafe, n, r2_type)
    bold    <- bold_column_max(cor_rafe)
    bold_b  <- bold
  } else {
    panel_a <- cor_trafe - cor_rafe
    panel_b <- r_squared(cor_trafe, n, r2_type) - r_squared(cor_rafe, n, r2_type)
    bold    <- panel_a > 0
    bold_b  <- panel_b > 0
  }

  write_matrix_table(panel_a, paste0(name, "_panel_a_correlation"),
                     bold = bold, col_labels = strategies$label)
  write_matrix_table(panel_b, paste0(name, "_panel_b_r2"),
                     bold = bold_b, col_labels = strategies$label)
  invisible(list(panel_a = panel_a, panel_b = panel_b))
}

#' Table 1 export.
write_bound_table <- function(tab, name) {
  write_csv(tab, file.path(paths$tables, paste0(name, ".csv")))

  body <- tibble(
    `Cov. restrictions` = as.character(tab$variant),
    `RAFE-`          = fmt_num(tab$mean_rafe, 2),
    `T-RAFE-`        = fmt_num(tab$mean_trafe, 2),
    `% RAFE-`        = formatC(100 * tab$share_rafe, format = "f", digits = 0),
    `% T-RAFE-`      = formatC(100 * tab$share_trafe, format = "f", digits = 0),
    `Dist. RAFE-`    = sprintf("%.2f [%.2f]", tab$dist_rafe, tab$dist_rafe_sd),
    `Dist. T-RAFE-`  = sprintf("%.2f [%.2f]", tab$dist_trafe, tab$dist_trafe_sd)
  )
  tex <- knitr::kable(body, format = "latex", booktabs = TRUE, escape = TRUE,
                      linesep = "", align = "lrrrrrr")
  writeLines(tex, file.path(paths$tables, paste0(name, ".tex")))
  invisible(tab)
}
