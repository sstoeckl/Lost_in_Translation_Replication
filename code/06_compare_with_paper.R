# ==============================================================================
# 06_compare_with_paper.R
# Compares every number in the generated Tables 1-5, A1 and A2 with the values
# printed in the published article (published_values/*.csv).
#
# A cell is flagged as matching if it agrees with the published value at the
# precision reported in the paper (3 decimals; Table 1: 2 decimals / whole %).
# Small deviations are expected with data vintages other than April 2025.
#
# Output: output/tables/comparison_with_paper.csv
# ==============================================================================

source(file.path("code", "00_setup.R"))

#' Long-format comparison of one generated table with its published version.
compare_table <- function(name) {
  published <- read_csv(file.path(paths$published, paste0(name, ".csv")),
                        show_col_types = FALSE)
  generated <- read_csv(file.path(paths$tables, paste0(name, ".csv")),
                        show_col_types = FALSE)
  key <- names(published)[1]
  if (name == "table_1_sharpe_gap_bound_sim") {
    generated <- mutate(generated, variant = as.character(variant))
  }

  to_long <- function(df, value) {
    df %>%
      mutate(across(-all_of(key), as.numeric)) %>%
      pivot_longer(-all_of(key), names_to = "column", values_to = value)
  }

  inner_join(to_long(published, "published"), to_long(generated, "generated"),
             by = c(key, "column")) %>%
    rename(row = all_of(key)) %>%
    filter(!is.na(published)) %>%
    mutate(
      table = name,
      # 3 decimals; Table 1 reports 2 decimals and whole percentages
      tolerance = if (name == "table_1_sharpe_gap_bound_sim") 0.005 else 0.0005,
      abs_diff  = abs(generated - published),
      matches   = abs_diff <= tolerance + 1e-9,
      .before = 1
    )
}

tables <- tools::file_path_sans_ext(list.files(paths$published, pattern = "\\.csv$"))
comparison <- map_dfr(tables, compare_table)

write_csv(comparison, file.path(paths$tables, "comparison_with_paper.csv"))

comparison %>%
  group_by(table) %>%
  summarise(cells = n(), matching = sum(matches),
            max_abs_diff = max(abs_diff), .groups = "drop") %>%
  print(n = Inf)

log_msg(sum(comparison$matches), " of ", nrow(comparison),
        " published table cells match at the reported precision; ",
        "see output/tables/comparison_with_paper.csv")
