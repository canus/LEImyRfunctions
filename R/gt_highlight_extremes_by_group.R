#' Highlight Group-wise Minimum and Maximum Values in a gt Table
#'
#' @param gt_table A `gt` table object.
#' @param data The data frame the table is based on (must match row order of `gt_table`).
#' @param group_col Character. Column name to group by.
#' @param cols Optional. Character vector of columns to consider (numeric only used).
#' @param exclude_zeros_for_min Logical. If `TRUE`, exclude zeros when finding minima.
#' @param exclude_zeros_for_max Logical. If `TRUE`, exclude zeros when finding maxima.
#' @param min_threshold Numeric. Minimum value to consider for minima.
#' @param exclude_near_zero_for_min Logical. If `TRUE`, exclude near-zero values for minima.
#' @param exclude_near_zero_for_max Logical. If `TRUE`, exclude near-zero values for maxima.
#' @param near_zero_cutoff Numeric. Threshold for "near zero" (default: `1e-9`).
#' @param finite_only Logical. If `TRUE`, ignore infinite values.
#' @param tolerance Numeric. Tolerance for ties.
#' @param style_max A `cell_text` object for styling max values.
#' @param style_min A `cell_text` object for styling min values.
#'
#' @return A styled `gt` table.
#'
#' @examples
#' # Load the dataset included in this package
#'  data("highlight", package = "LEImyRfunctions")
#'
#' # Build table
#'
#' gt_tbl <- gt::gt(highlight)
#'
#' # Apply highlighting using the group column present in your dataset (adjust if needed)
#'   gt_tbl <- highlight_extremes_by_group(
#'     gt_table = gt_tbl,
#'     data = highlight,
#'     group_col = "group",        # change if your dataset uses a different grouping column
#'     cols = NULL,                # NULL = auto-detect numeric columns
#'     exclude_zeros_for_min = TRUE,
#'     exclude_zeros_for_max = FALSE,
#'     finite_only = TRUE,
#'     tolerance = 0
#'     )
#'
#' # Print the table (interactive environments will render it)
#' # gt_tbl
#'
#' @importFrom gt gt tab_style cells_body cell_text
#' @importFrom stats ave
#' @export


highlight_extremes_by_group <- function(
    gt_table,
    data,
    group_col = "group",
    cols = NULL,
    exclude_zeros_for_min = TRUE,
    exclude_zeros_for_max = FALSE,
    min_threshold = NULL,
    exclude_near_zero_for_min = FALSE,
    exclude_near_zero_for_max = FALSE,
    near_zero_cutoff = 1e-9,
    finite_only = TRUE,
    tolerance = 0,
    style_max = cell_text(weight = "bold", color = "#008080"),
    style_min = cell_text(weight = "bold", color = "#FF7F50")
) {
  # Validate group_col
  if (!(group_col %in% names(data))) {
    stop(sprintf("Column '%s' not found in 'data'.", group_col))
  }

  # Identify numeric columns
  numeric_cols <- if (is.null(cols)) {
    names(data)[vapply(data, is.numeric, logical(1))]
  } else {
    cols[vapply(data[cols], is.numeric, logical(1))]
  }
  if (length(numeric_cols) == 0) return(gt_table)

  # Helper to build masks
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

  # Group-wise max/min
  grp_max <- function(v) {
    ave(v, data[[group_col]], FUN = function(vv) {
      mask <- build_mask(vv, for_min = FALSE)
      vv_masked <- vv[mask]
      if (length(vv_masked) == 0) NA_real_ else max(vv_masked, na.rm = TRUE)
    })
  }

  grp_min <- function(v) {
    ave(v, data[[group_col]], FUN = function(vv) {
      mask <- build_mask(vv, for_min = TRUE)
      vv_masked <- vv[mask]
      if (length(vv_masked) == 0) NA_real_ else min(vv_masked, na.rm = TRUE)
    })
  }

  # Apply styling
  for (col_name in numeric_cols) {
    x <- data[[col_name]]
    gmax <- grp_max(x)
    gmin <- grp_min(x)

    # Max
    if (any(!is.na(gmax))) {
      mask_max <- build_mask(x, for_min = FALSE)
      gt_table <- gt_table %>%
        tab_style(
          style = style_max,
          locations = cells_body(columns = col_name, rows = mask_max & !is.na(gmax) & (abs(x - gmax) <= tolerance))
        )
    }

    # Min
    if (any(!is.na(gmin))) {
      mask_min <- build_mask(x, for_min = TRUE)
      gt_table <- gt_table %>%
        tab_style(
          style = style_min,
          locations = cells_body(columns = col_name, rows = mask_min & !is.na(gmin) & (abs(x - gmin) <= tolerance))
        )
    }
  }

  gt_table
}
