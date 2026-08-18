
#' Highlight Row-wise Minimum and Maximum Values in a gt Table
#'
#' @param gt_table A `gt` table object.
#' @param data The data frame the table is based on.
#' @param cols Optional. Character vector of columns to consider. If `NULL`, all numeric columns are used.
#' @param exclude_zeros_for_min Logical. If `TRUE`, exclude zeros when finding minima.
#' @param exclude_zeros_for_max Logical. If `TRUE`, exclude zeros when finding maxima.
#' @param min_threshold Numeric. Minimum value to consider for minima. Overrides zero/near-zero rules if provided.
#' @param exclude_near_zero_for_min Logical. If `TRUE`, exclude values near zero (using `near_zero_cutoff`) for minima.
#' @param exclude_near_zero_for_max Logical. If `TRUE`, exclude values near zero (using `near_zero_cutoff`) for maxima.
#' @param near_zero_cutoff Numeric. Threshold for "near zero" (default: `1e-9`).
#' @param finite_only Logical. If `TRUE`, ignore infinite values (`Inf`, `-Inf`).
#' @param tolerance Numeric. Treat values within this distance as equal (for ties).
#' @param style_max A `cell_text` object for styling max values (default: bold teal).
#' @param style_min A `cell_text` object for styling min values (default: bold coral).
#'
#' @return A styled `gt` table with rowwise minima and maxima highlighted in the selected columns.
#'
#' @importFrom gt tab_style cells_body cell_text
#' @importFrom stats setNames

#' @export


highlight_extremes_rowwise <- function(
    gt_table,
    data,
    cols = NULL,
    exclude_zeros_for_min = TRUE,
    exclude_zeros_for_max = TRUE,
    min_threshold = NULL,
    exclude_near_zero_for_min = FALSE,
    exclude_near_zero_for_max = FALSE,
    near_zero_cutoff = 1e-9,
    finite_only = TRUE,
    tolerance = 0,
    style_max = cell_text(weight = "bold", color = "#008080"),
    style_min = cell_text(weight = "bold", color = "#FF7F50")
) {
  # Validate inputs
  if (!is.null(cols) && !all(cols %in% names(data))) {
    stop("All columns in `cols` must exist in `data`.")
  }

  # Identify numeric columns
  numeric_cols <- if (is.null(cols)) {
    names(data)[vapply(data, is.numeric, logical(1))]
  } else {
    cols[vapply(data[cols], is.numeric, logical(1))]
  }
  if (length(numeric_cols) == 0) return(gt_table)

  # Helper to build masks (vectorized for a single row vector)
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

  # We'll create logical row masks (length nrow(data)) for each column,
  # indicating where to apply styles for max and min.
  n <- nrow(data)
  apply_max <- setNames(vector("list", length(numeric_cols)), numeric_cols)
  apply_min <- setNames(vector("list", length(numeric_cols)), numeric_cols)
  for (nm in numeric_cols) {
    apply_max[[nm]] <- rep(FALSE, n)
    apply_min[[nm]] <- rep(FALSE, n)
  }

  # Iterate rows, compute rowwise candidates, then mark columns to style in that row
  for (i in seq_len(n)) {
    v <- unlist(data[i, numeric_cols, drop = FALSE], use.names = TRUE)

    # Rowwise MAX
    mask_max <- build_mask(v, for_min = FALSE)
    if (any(mask_max)) {
      max_candidates <- v[mask_max]
      max_val <- suppressWarnings(max(max_candidates, na.rm = TRUE))
      if (is.finite(max_val)) {
        cols_max <- names(v)[mask_max & (abs(v - max_val) <= tolerance)]
        if (length(cols_max)) {
          for (nm in cols_max) apply_max[[nm]][i] <- TRUE
        }
      }
    }

    # Rowwise MIN
    mask_min <- build_mask(v, for_min = TRUE)
    if (any(mask_min)) {
      min_candidates <- v[mask_min]
      min_val <- suppressWarnings(min(min_candidates, na.rm = TRUE))
      if (is.finite(min_val)) {
        cols_min <- names(v)[mask_min & (abs(v - min_val) <= tolerance)]
        if (length(cols_min)) {
          for (nm in cols_min) apply_min[[nm]][i] <- TRUE
        }
      }
    }
  }

  # Apply styles column-by-column, rows as logical mask
  for (nm in numeric_cols) {
    rows_max <- apply_max[[nm]]
    if (any(rows_max, na.rm = TRUE)) {
      gt_table <- gt_table %>%
        tab_style(
          style = style_max,
          locations = cells_body(columns = nm, rows = rows_max)
        )
    }
    rows_min <- apply_min[[nm]]
    if (any(rows_min, na.rm = TRUE)) {
      gt_table <- gt_table %>%
        tab_style(
          style = style_min,
          locations = cells_body(columns = nm, rows = rows_min)
        )
    }
  }

  gt_table
}
