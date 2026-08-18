#' Highlight Extremes in Group Summary Rows
#'
#' @param gt_table A `gt` table object.
#' @param data The data frame the table is based on.
#' @param group_col Character. Column name to group by.
#' @param summary_label Character. Label of the summary row (e.g., "Subtotal").
#' @param cols Optional. Character vector of columns to consider.
#' @param mode Character. Orientation: `"rowwise"` (per group) or `"columnwise"` (per column).
#' @param exclude_zeros_for_min Logical. If `TRUE`, exclude zeros when finding minima.
#' @param exclude_zeros_for_max Logical. If `TRUE`, exclude zeros when finding maxima.
#' @param exclude_near_zero_for_min Logical. If `TRUE`, exclude near-zero values for minima.
#' @param exclude_near_zero_for_max Logical. If `TRUE`, exclude near-zero values for maxima.
#' @param near_zero_cutoff Numeric. Threshold for "near zero" (default: `1e-9`).
#' @param min_threshold Numeric. Minimum value to consider for minima.
#' @param highlight_max Logical. If `TRUE`, highlight maxima.
#' @param highlight_min Logical. If `TRUE`, highlight minima.
#' @param finite_only Logical. If `TRUE`, ignore infinite values.
#' @param tolerance Numeric. Tolerance for ties.
#' @param style_max A `cell_text` object for styling max values.
#' @param style_min A `cell_text` object for styling min values.
#'
#' @return A styled `gt` table.
#'
#' @examples
#' # Load the dataset included in this package
#' data("highlight", package = "LEImyRfunctions")
#'
#' # Build a grouped gt table and add summary rows labeled "Subtotal"
#' numeric_cols <- names(highlight)[vapply(highlight, is.numeric, FUN.VALUE = logical(1))]
#' gt_tbl <- gt::gt(highlight, groupname_col = "group") |>
#'   gt::summary_rows(
#'     groups = unique(highlight[["group"]]),
#'     columns = numeric_cols,
#'     fns = list(Subtotal = ~ sum(.x, na.rm = TRUE))
#'   )
#'
#' # Apply highlighting
#' gt_tbl <- highlight_extremes_in_group_summaries(
#'   gt_table = gt_tbl,
#'   data = highlight,
#'   mode = "rowwise",
#'   group_col = "group",
#'   cols = NULL,
#'   exclude_zeros_for_min = TRUE,
#'   exclude_zeros_for_max = FALSE,
#'   finite_only = TRUE,
#'   tolerance = 0
#' )
#'
#' # Print the table (interactive environments will render it)
#' # gt_tbl
#'
#' @importFrom gt tab_style cells_body cell_text cells_summary
#' @importFrom dplyr group_by summarise across all_of
#' @importFrom rlang .data
#' @importFrom magrittr %>%
#' @importFrom stats ave
#' @export


highlight_extremes_in_group_summaries <- function(
    gt_table,
    data,
    group_col = "group",
    summary_label = "Subtotal",
    cols = NULL,
    mode = c("rowwise", "columnwise"),
    exclude_zeros_for_min = TRUE,
    exclude_zeros_for_max = FALSE,
    exclude_near_zero_for_min = FALSE,
    exclude_near_zero_for_max = FALSE,
    near_zero_cutoff = 1e-9,
    min_threshold = NULL,
    highlight_max = TRUE,
    highlight_min = TRUE,
    finite_only = TRUE,
    tolerance = 0,
    style_max = cell_text(weight = "bold", color = "#ADD8E6"),
    style_min = cell_text(weight = "bold", color = "#FFB380")
) {
  mode <- match.arg(mode)

  # Identify numeric columns
  numeric_cols <- if (is.null(cols)) {
    names(data)[vapply(data, is.numeric, logical(1))]
  } else {
    cols[vapply(data[cols], is.numeric, logical(1))]
  }
  if (length(numeric_cols) == 0) return(gt_table)

  # Summarize data by group
  df_sum <- data %>%
    dplyr::group_by(.data[[group_col]]) %>%
    dplyr::summarise(dplyr::across(dplyr::all_of(numeric_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop")

  # Helper to build masks
  build_mask <- function(v, for_min = FALSE) {
    mask <- !is.na(v)
    if (finite_only) mask <- mask & is.finite(v)

    if (for_min) {
      if (!is.null(min_threshold)) {
        mask <- mask & (v >= min_threshold)
      } else if (exclude_near_zero_for_min) {
        mask <- mask & (abs(v) > near_zero_cutoff)
      } else if (exclude_zeros_for_min) {
        mask <- mask & (v != 0)
      }
    } else {
      if (exclude_near_zero_for_max) {
        mask <- mask & (abs(v) > near_zero_cutoff)
      } else if (exclude_zeros_for_max) {
        mask <- mask & (v != 0)
      }
    }
    mask
  }

  if (mode == "columnwise") {
    # Per column: highlight min/max across groups
    for (col_name in numeric_cols) {
      s <- df_sum[[col_name]]
      grps <- df_sum[[group_col]]

      # Max
      if (highlight_max && any(!is.na(s))) {
        mask_max <- build_mask(s, for_min = FALSE)
        if (any(mask_max)) {
          max_val <- max(s[mask_max], na.rm = TRUE)
          if (is.finite(max_val)) {
            grps_max <- grps[mask_max & (abs(s - max_val) <= tolerance)]
            for (g in grps_max) {
              gt_table <- gt_table %>%
                tab_style(
                  style = style_max,
                  locations = cells_summary(groups = g, rows = summary_label, columns = col_name)
                )
            }
          }
        }
      }

      # Min
      if (highlight_min && any(!is.na(s))) {
        mask_min <- build_mask(s, for_min = TRUE)
        if (any(mask_min)) {
          min_val <- min(s[mask_min], na.rm = TRUE)
          if (is.finite(min_val)) {
            grps_min <- grps[mask_min & (abs(s - min_val) <= tolerance)]
            for (g in grps_min) {
              gt_table <- gt_table %>%
                tab_style(
                  style = style_min,
                  locations = cells_summary(groups = g, rows = summary_label, columns = col_name)
                )
            }
          }
        }
      }
    }
  } else {
    # Per group: highlight min/max across columns
    for (i in seq_len(nrow(df_sum))) {
      g <- df_sum[[group_col]][i]
      s <- as.numeric(df_sum[i, numeric_cols, drop = TRUE])
      names(s) <- numeric_cols

      # Max
      if (highlight_max && any(!is.na(s))) {
        mask_max <- build_mask(s, for_min = FALSE)
        if (any(mask_max)) {
          max_val <- max(s[mask_max], na.rm = TRUE)
          if (is.finite(max_val)) {
            cols_max <- names(s)[mask_max & (abs(s - max_val) <= tolerance)]
            for (col in cols_max) {
              gt_table <- gt_table %>%
                tab_style(
                  style = style_max,
                  locations = cells_summary(groups = g, rows = summary_label, columns = col)
                )
            }
          }
        }
      }

      # Min
      if (highlight_min) {
        mask_min <- build_mask(s, for_min = TRUE)
        if (any(mask_min)) {
          min_val <- min(s[mask_min], na.rm = TRUE)
          if (is.finite(min_val)) {
            cols_min <- names(s)[mask_min & (abs(s - min_val) <= tolerance)]
            for (col in cols_min) {
              gt_table <- gt_table %>%
                tab_style(
                  style = style_min,
                  locations = cells_summary(groups = g, rows = summary_label, columns = col)
                )
            }
          }
        }
      }
    }
  }

  gt_table
}
