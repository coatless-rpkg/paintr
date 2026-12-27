# How wide the columns are.
#
# Widths are in row heights, so a column of width 1 holds square cells. They are estimated
# from the number of characters and not measured, because the cell table has to be the same
# on every device.

#' Width of every drawn column
#'
#' A column is as wide as its longest text needs. Columns that are formatted as one unit
#' share a width, which keeps the cells of a matrix equal while the columns of a data frame
#' differ.
#'
#' Two kinds of cell ask for no width: one without text, and one that spans several
#' columns. The title of an array's slice spans the slice. If it counted, it would widen
#' its first column, and with it every column that shares a width. [span_widths()] fits
#' the text of such a cell to the columns it spans instead.
#'
#' @param cells A cell table, from [paint_cells()].
#' @param char_w Width of one character at full size.
#' @param pad Space to leave beside the text, both sides together.
#' @param min_w Narrowest a column may be. At `1`, a matrix of short values has square
#'   cells.
#'
#' @return A numeric vector with a width for each drawn column.
#'
#' @keywords internal
#' @noRd
column_widths <- function(cells, char_w = 0.35, pad = 0.3, min_w = 1) {
  need <- nchar(paste0(cells$sig, cells$insig)) * cells$size_rel * char_w + pad
  need[!nzchar(cells$sig) & !nzchar(cells$insig)] <- 0
  need[cells$col_end > cells$col] <- 0

  n_col <- max(cells$col)
  out <- numeric(n_col)
  unit <- rep(NA_integer_, n_col)
  for (k in seq_len(n_col)) {
    here <- cells$col == k
    out[[k]] <- max(0, need[here])
    unit[[k]] <- cells$fmt_group[here & cells$kind == "value"][1L]
  }
  for (u in unique(unit[!is.na(unit)])) {
    shared <- which(unit == u)
    out[shared] <- max(out[shared])
  }
  out <- pmax(min_w, out)

  # The empty columns between the elements of a spaced list have a width of their own,
  # which may be less than `min_w`.
  gap <- attr(cells, "sep_w")
  if (!is.null(gap)) {
    empty <- which(!is.na(gap))
    out[empty] <- gap[empty]
  }
  out
}

#' The width that the text of each cell has to fit into
#'
#' Its column, or all the columns that it spans.
#'
#' A cell in one column reads that column's width directly. Subtracting two cumulative sums
#' would give the same number apart from rounding error, and the rounding error would
#' change the fitted font size.
#'
#' @param cells A cell table, from [paint_cells()].
#' @param col_w Column widths, from [column_widths()].
#'
#' @return A numeric vector with a width for each cell.
#'
#' @keywords internal
#' @noRd
span_widths <- function(cells, col_w) {
  out <- col_w[cells$col]
  spans <- which(cells$col_end > cells$col)
  if (length(spans) > 0L) {
    edge <- c(0, cumsum(col_w))
    out[spans] <- edge[cells$col_end[spans] + 1L] - edge[cells$col[spans]]
  }
  out
}
