#' Draw a vector
#'
#' `paint_vector()` draws a vector with base graphics, on the current device.
#' `gpaint_vector()` draws the same picture as a `ggplot` object.
#'
#' @param data A vector. Factors, dates and other atomic vectors that carry a class are
#'   accepted too.
#' @param layout Draw the vector `"vertical"` (the default), one element per row, or
#'   `"horizontal"`, one element per column.
#' @param show_indices Where to draw the index `[i]` of each element: `"none"` (the
#'   default), `"inside"` its cell, or `"outside"`, beside or above it. A vector has one
#'   index, so this takes a single value.
#' @param show_names Draw the names of the vector, when it has any? Default: `TRUE`. They
#'   sit where `show_indices = "outside"` would put the index, and that takes their place.
#'   To see both, use `show_indices = "inside"`.
#' @param max_name_chars Longest a name may be before it is cut short, in a horizontal
#'   vector. Default: `8`. The names of a vertical vector have a margin of their own and
#'   are cut short at `max_chars`.
#' @param highlight_area Which elements to fill: a logical vector as long as `data`, from
#'   [highlight_data()] or from a comparison such as `data > 5`. A single `TRUE` or
#'   `FALSE` applies to every element, and `NA` counts as `FALSE`. `NULL` (the default)
#'   fills nothing.
#' @param highlight_locations A shorter way to write `highlight_area`: the positions, or
#'   the names, of the elements to fill. The two cannot be combined.
#' @param max_rows,max_cols Most elements to draw before the middle is left out:
#'   `max_rows` for a vertical vector and `max_cols` for a horizontal one. Defaults: `20`
#'   and `15`. A note under the picture says how many are hidden.
#' @inheritParams paint_matrix
#'
#' @return
#' `paint_vector()` returns a description of the picture it drew, invisibly. See
#' [paint_matrix()] for what is in it. `gpaint_vector()` returns a `ggplot` object.
#'
#' @inheritSection paint_matrix Adding to the ggplot2 version
#'
#' @family painters
#' @rdname paint-vector
#' @export
#' @examples
#' readings <- c(-3, 5, NA, Inf, 2, 1)
#' paint_vector(readings)
#'
#' # Lay it on its side, with the index of each element inside its cell
#' paint_vector(readings, layout = "horizontal", show_indices = "inside")
#'
#' # Index outside, three elements highlighted by position
#' paint_vector(readings, show_indices = "outside", highlight_locations = c(2, 4, 6))
#'
#' # Highlight the elements that meet a condition
#' paint_vector(readings, highlight_area = readings > 1)
#'
#' # Names are drawn when the vector has them
#' steps <- c(mon = 4200, tue = 8150, wed = 6890)
#' paint_vector(steps)
#'
#' # The name beside the cell, the index inside it
#' paint_vector(steps, show_indices = "inside")
paint_vector <- function(
    data,
    layout = c("vertical", "horizontal"),
    show_indices = c("none", "inside", "outside"),
    highlight_area = NULL,
    highlight_color = NULL,
    graph_title = paste0("Data Object: ", deparse(substitute(data))),
    graph_subtitle = NULL,
    sigfig = 3L,
    subtle_digits = c("insignificant", "rounded", "none"),
    max_chars = 12L,
    max_rows = 20L,
    max_cols = 15L,
    show_all = FALSE,
    fontsize = NULL,
    family = "mono",
    palette = NULL,
    show_names = TRUE,
    max_name_chars = 8L,
    highlight_locations = NULL) {
  paint_picture("vector", environment())
}

#' @rdname paint-vector
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' # The same pictures with ggplot2
#' gpaint_vector(readings)
#'
#' gpaint_vector(letters[1:5], layout = "horizontal", show_indices = "outside")
gpaint_vector <- function(
    data,
    layout = c("vertical", "horizontal"),
    show_indices = c("none", "inside", "outside"),
    highlight_area = NULL,
    highlight_color = NULL,
    graph_title = paste0("Data Object: ", deparse(substitute(data))),
    graph_subtitle = NULL,
    sigfig = 3L,
    subtle_digits = c("insignificant", "rounded", "none"),
    max_chars = 12L,
    max_rows = 20L,
    max_cols = 15L,
    show_all = FALSE,
    fontsize = NULL,
    family = "mono",
    palette = NULL,
    show_names = TRUE,
    max_name_chars = 8L,
    highlight_locations = NULL) {
  gpaint_picture("vector", environment())
}

#' Describe a vector as a grid
#'
#' One column when it is drawn vertically, one row when it is drawn horizontally. See
#' [paint_cells()] for the parts of a grid.
#'
#' The index inside a cell is always a position. The name is beside the cell already, so
#' the two together say both ways to reach the value.
#'
#' @keywords internal
#' @noRd
vector_grid <- function(data, highlight_area, show_indices, show_names, layout) {
  n <- length(data)
  vertical <- layout == "vertical"
  size <- if (vertical) c(n, 1L) else c(1L, n)
  check_size(n, paste("The data has", size[[1L]], "rows and", size[[2L]], "columns"))
  show_indices <- match.arg(show_indices, c("none", "inside", "outside"))
  outside <- show_indices == "outside"
  names <- if (isTRUE(show_names) && !outside) axis_names(data)
  list(
    depth = rep(size[[1L]], size[[2L]]),
    mask = resolve_highlight(highlight_area, size, is_vec = TRUE),
    units = function(at) list(strip_asis(data[if (vertical) at$rows else at$cols])),
    subscript = function(i, j) paste0("[", if (vertical) i else j, "]"),
    index = list(
      row = outside && vertical, column = outside && !vertical,
      cell = show_indices == "inside"
    ),
    row_names = if (vertical) names,
    col_names = if (!vertical) names,
    max_rows = 20L, max_cols = 15L,
    nouns = "element"
  )
}
