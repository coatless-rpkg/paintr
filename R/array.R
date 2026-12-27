#' Draw an array, one block per slice
#'
#' `paint_array()` draws an array with base graphics, on the current device.
#' `gpaint_array()` draws the same picture as a `ggplot` object.
#'
#' An array of three or more dimensions is drawn as a set of matrices, one for each slice.
#' The title of each says which slice it is, such as `, , 2`. A three-dimensional array is
#' laid out in one row. A four-dimensional one is laid out as a grid, with the third
#' dimension across and the fourth down.
#'
#' \if{html}{\figure{diagram-array.svg}{options: width="600" alt="Two pictures of an array with two rows, three columns and two slices. At the top the slices lie on each other like two cards, the first one in front. At the bottom they are side by side, with the labels , , 1 and , , 2 above them. The value in row 2, column 3 of slice 2 is filled in both."}}
#'
#' A matrix is an array with one slice, and is drawn as [paint_matrix()] draws it. So is a
#' table of two factors.
#'
#' The array is formatted as one block and drawn at one text size, so the same value looks
#' the same in every slice.
#'
#' @param data An array or a table with at least two dimensions.
#' @param show_indices Which index labels to draw: `"none"` (the default), `"row"` for
#'   `[1, , 3]` beside each row, `"column"` for `[, 2, 3]` above each column, `"cell"` for
#'   `[1, 2, 3]` inside each cell, or `"all"` for all three. Ask for several at once with a
#'   vector. Each label has a place for every dimension, because `a[1, 2]` is an error for a
#'   three-dimensional array. Inside a cell, names are used where there are any, as in
#'   `["1st", "Male", "Child"]`, unless they are longer than `max_name_chars` or are used
#'   more than once.
#' @param show_dimnames Which of the array's `dimnames()` to draw: `"all"` (the default),
#'   `"row"`, `"column"`, `"slice"` or `"none"`. `"slice"` puts the names in the titles, as
#'   in `, , Child, No` rather than `, , 1, 1`. An index label takes the place of the names
#'   on the same side.
#' @param max_name_chars Longest a column or slice name may be before it is cut short.
#'   Default: `8`.
#' @param max_slices Most slices to draw along each further dimension before the middle
#'   ones are left out. Default: `4`. A `"..."` stands in for the ones that are hidden, and
#'   a note under the picture says how many there are.
#' @param slices_per_row How many slices to draw in a row before starting the next. `NULL`
#'   (the default) lays them out by dimension, as described above. Each slice keeps its
#'   title, so wrapping changes where it is drawn and not what it is called.
#' @param max_rows,max_cols Most rows and columns to draw of each slice before the middle
#'   is left out. `NULL` (the default) is `10` and `8`, or the `20` and `15` of
#'   [paint_matrix()] for an array with two dimensions.
#' @param highlight_area Which cells to fill: a logical array the same shape as `data`, from
#'   [highlight_data()] or from a comparison such as `data > 5`. A single `TRUE` or `FALSE`
#'   applies to every cell, and `NA` counts as `FALSE`. `NULL` (the default) fills nothing.
#' @param highlight_rows,highlight_columns,highlight_locations A shorter way to write
#'   `highlight_area`. `highlight_rows` and `highlight_columns` fill that row or column of
#'   every slice. `highlight_locations` fills single cells, and is a matrix with a column
#'   for each dimension. Used together, they fill every cell that any of them selects. They
#'   cannot be combined with `highlight_area`.
#' @inheritParams paint_matrix
#'
#' @return
#' `paint_array()` returns a description of the picture it drew, invisibly. See
#' [paint_matrix()] for what is in it. `gpaint_array()` returns a `ggplot` object.
#'
#' @inheritSection paint_matrix Adding to the ggplot2 version
#'
#' @family painters
#' @rdname paint-array
#' @export
#' @examples
#' cube <- array(1:12, dim = c(2, 3, 2))
#' paint_array(cube)
#'
#' # Every label is an expression that works: cube[2, 3, 2] is 12
#' paint_array(cube, show_indices = "cell")
#'
#' # Highlight a row of every slice
#' paint_array(cube, highlight_rows = 1)
#'
#' # Six slices, three to a row
#' paint_array(array(1:36, dim = c(2, 3, 6)), slices_per_row = 3, show_all = TRUE)
#'
#' # A table of four factors: the third across, the fourth down
#' paint_array(Titanic)
paint_array <- function(
    data,
    show_indices = "none",
    highlight_area = NULL,
    highlight_color = NULL,
    graph_title = paste0("Data Object: ", deparse(substitute(data))),
    graph_subtitle = NULL,
    sigfig = 3L,
    subtle_digits = c("insignificant", "rounded", "none"),
    max_chars = 12L,
    max_rows = NULL,
    max_cols = NULL,
    max_slices = 4L,
    slices_per_row = NULL,
    show_all = FALSE,
    fontsize = NULL,
    family = "mono",
    palette = NULL,
    show_dimnames = "all",
    max_name_chars = 8L,
    highlight_rows = NULL,
    highlight_columns = NULL,
    highlight_locations = NULL) {
  paint_picture("array", environment())
}

#' @rdname paint-array
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' # The same picture with ggplot2
#' gpaint_array(cube, show_indices = "cell")
gpaint_array <- function(
    data,
    show_indices = "none",
    highlight_area = NULL,
    highlight_color = NULL,
    graph_title = paste0("Data Object: ", deparse(substitute(data))),
    graph_subtitle = NULL,
    sigfig = 3L,
    subtle_digits = c("insignificant", "rounded", "none"),
    max_chars = 12L,
    max_rows = NULL,
    max_cols = NULL,
    max_slices = 4L,
    slices_per_row = NULL,
    show_all = FALSE,
    fontsize = NULL,
    family = "mono",
    palette = NULL,
    show_dimnames = "all",
    max_name_chars = 8L,
    highlight_rows = NULL,
    highlight_columns = NULL,
    highlight_locations = NULL) {
  gpaint_picture("array", environment())
}
