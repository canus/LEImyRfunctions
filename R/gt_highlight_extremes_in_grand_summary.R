#' Highlight Extremes in Grand Summary Row
#'
#' @param gt_table A `gt` table object.
#' @param data The data frame the table is based on.
#' @param summary_label Character. Label of the grand summary row (e.g., "Total").
#' @param cols Optional. Character vector of columns to consider.
#' @param exclude_zeros_for_min Logical. If `TRUE`, exclude zeros when finding minima.
#' @param exclude_zeros_for_max Logical. If `TRUE`, exclude zeros when finding maxima.
#' @param exclude_near_zero_for_min Logical. If `TRUE`, exclude near-zero values for minima.
#' @param exclude_near_zero_for_max Logical. If `TRUE`, exclude near-zero values for maxima.
#' @param near_zero_cutoff Numeric. Threshold for "near zero" (default: `1e-9`).
#' @param min_threshold Numeric. Minimum value to consider for minima.
#' @param highlight_max Logical. If `TRUE`, highlight maxima.
#' @param highlight_min Logical. If `TRUE`, highlight minima.
#' @param finite_only Logical. If `TRUE`, ignore infinite values when computing totals and when testing extremes.
#' @param tolerance Numeric. Tolerance for ties.
#' @param style_max A `gt::cell_text` (or list of `gt::cell_*`) for styling max values.
#' @param style_min A `gt::cell_text` (or list of `gt::cell_*`) for styling min values.
#'
#' @return A styled `gt` table.
#'
#' @examples
#' # Load the dataset included in this package
#' data("highlight", package = "LEImyRfunctions")
#'
#' # Identify numeric columns
#' numeric_cols <- names(highlight)[vapply(highlight, is.numeric, FUN.VALUE = logical(1))]
#'
#' # Build a gt table and add a grand summary row labeled "Total"
#' gt_tbl <- gt::gt(highlight) |>
#'   gt::grand_summary_rows(
#'     columns = numeric_cols,
#'     fns = list(Total = ~ sum(.x, na.rm = TRUE))
#'   )
#'
#' # Apply highlighting to the grand summary row
#' gt_tbl <- highlight_extremes_in_grand_summary(
#'   gt_table = gt_tbl,
#'   data = highlight,
#'   cols = NULL,
#'   exclude_zeros_for_min = TRUE,
#'   exclude_zeros_for_max = FALSE,
#'   finite_only = TRUE,
#'   tolerance = 0
#' )
#'
#' @importFrom gt tab_style cell_text cells_grand_summary
#' @importFrom dplyr across all_of
#' @importFrom rlang .data
#' @importFrom magrittr %>%
#' @export


highlight_extremes_in_grand_summary <- function(
    gt_table,
    data,
    summary_label = "Total",
    cols = NULL,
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
    style_max = gt::cell_text(weight = "bold", color = "#ADD8E6"),
    style_min = gt::cell_text(weight = "bold", color = "#FFB380")
) {
  # Identify numeric columns to consider
  numeric_cols <- if (is.null(cols)) {
    names(data)[vapply(data, is.numeric, logical(1))]
  } else {
    cols[vapply(data[cols], is.numeric, logical(1))]
  }
  if (length(numeric_cols) == 0) return(gt_table)

  # Compute totals per numeric column (respect finite_only if requested)
  totals <- vapply(
    numeric_cols,
    function(col) {
      x <- data[[col]]
      if (finite_only) x <- x[is.finite(x)]
      sum(x, na.rm = TRUE)
    },
    numeric(1)
  )

  # Helper to build masks over totals
  build_mask <- function(v, for_min = FALSE) {
    mask <- !is.na(v)
    if (finite_only) mask <- mask & is.finite(v)

    if (for_min) {
      if (!is.null(min_threshold)) {
        mask <- mask & (v >= min_threshold)
      } else if (exclude_near_zero_for_min) {
        mask <- mask & (abs(v) >= near_zero_cutoff)
      } else if (exclude_zeros_for_min) {
        mask <- mask & (v != 0)
      }
    } else {
      if (exclude_near_zero_for_max) {
        mask <- mask & (abs(v) >= near_zero_cutoff)
      } else if (exclude_zeros_for_max) {
        mask <- mask & (v != 0)
      }
    }
    mask
  }

  # Highlight maxima across column totals
  if (isTRUE(highlight_max) && any(!is.na(totals))) {
    mask_max <- build_mask(totals, for_min = FALSE)
    if (any(mask_max)) {
      max_val <- max(totals[mask_max], na.rm = TRUE)
      if (is.finite(max_val)) {
        max_cols <- names(totals)[mask_max & (abs(totals - max_val) <= tolerance)]
        if (length(max_cols) > 0) {
          gt_table <- gt_table %>%
            gt::tab_style(
              style = style_max,
              locations = gt::cells_grand_summary(
                rows = summary_label,
                columns = dplyr::all_of(max_cols)
              )
            )
        }
      }
    }
  }

  # Highlight minima across column totals
  if (isTRUE(highlight_min) && any(!is.na(totals))) {
    mask_min <- build_mask(totals, for_min = TRUE)
    if (any(mask_min)) {
      min_val <- min(totals[mask_min], na.rm = TRUE)
      if (is.finite(min_val)) {
        min_cols <- names(totals)[mask_min & (abs(totals - min_val) <= tolerance)]
        if (length(min_cols) > 0) {
          gt_table <- gt_table %>%
            gt::tab_style(
              style = style_min,
              locations = gt::cells_grand_summary(
                rows = summary_label,
                columns = dplyr::all_of(min_cols)
              )
            )
        }
      }
    }
  }

  gt_table
}
