#' Draw a matrix
#'
#' `paint_matrix()` draws a matrix with base graphics, on the current device.
#' `gpaint_matrix()` draws the same picture as a `ggplot` object.
#'
#' A matrix holds one type of data, so it is formatted as one block: the same value
#' looks the same in every cell, and one very large number switches the whole matrix to
#' scientific notation.
#'
#' A picture is a plot like any other. Put several on a page with `par(mfrow = )` or
#' [graphics::layout()].
#'
#' @param data A matrix.
#' @param show_indices Which index labels to draw: `"none"` (the default), `"row"` for
#'   `[1, ]` beside each row, `"column"` for `[, 1]` above each column, `"cell"` for
#'   `[1, 1]` inside each cell, or `"all"` for all three. Ask for several at once with a
#'   vector, such as `c("row", "column")`. Each label is the expression to type after the
#'   name of the matrix to reach what it labels. Inside a cell, a row or a column that has a
#'   name goes by it, as in `["Mazda", "mpg"]`, unless the name is longer than
#'   `max_name_chars` or is used more than once.
#' @param show_dimnames Which of the matrix's `dimnames()` to draw: `"all"` (the
#'   default), `"row"`, `"column"` or `"none"`. An axis without names draws nothing.
#'   `show_indices = "row"` and `"column"` take the place of the names on that side.
#' @param max_name_chars Longest a column name may be before it is cut short. Default:
#'   `8`. Every column of a matrix is as wide as the widest, so one long name widens them
#'   all. Row names have a margin of their own and are cut short at `max_chars`.
#' @param highlight_area Which cells to fill: a logical matrix the same shape as `data`,
#'   from [highlight_data()] or from a comparison such as `data > 5`. A single `TRUE` or
#'   `FALSE` applies to every cell, and `NA` counts as `FALSE`. `NULL` (the default)
#'   fills nothing.
#' @param highlight_color Colour to fill the highlighted cells with. The default, `NULL`,
#'   is the colour that belongs to the `palette`.
#' @param highlight_rows,highlight_columns,highlight_locations A shorter way to write
#'   `highlight_area`: the rows, columns or cells to fill, given as [highlight_data()]
#'   takes them. `highlight_rows = 1` fills the first row. Used together, they fill every
#'   cell that any of them selects. They cannot be combined with `highlight_area`.
#' @param graph_title Title, drawn at the top left. The default names the expression
#'   that was passed as `data`. `NULL` draws no title.
#' @param graph_subtitle Subtitle, drawn under the title. `NULL` (the default) describes
#'   the data: its full size, whatever part of it is drawn, and its class. `NA` or `""`
#'   draws no subtitle.
#' @param sigfig Significant digits to draw in full ink, from 1 to 15. Default: `3`. The
#'   whole part of a number is always complete, and its further digits are grey: `1234` ends
#'   in a grey `4`. Further decimals are rounded away: `3.14159` is drawn as `3.14`.
#' @param subtle_digits Which digits to draw in grey: `"insignificant"` (the default) for
#'   all that come after the first `sigfig`, `"rounded"` for those of numbers that
#'   had to be rounded, or `"none"`.
#' @param max_chars Longest a string may be before it is cut short. Default: `12`.
#' @param max_rows,max_cols Most rows and columns to draw before the middle is left out.
#'   Defaults: `20` and `15`. A note under the picture says how many are hidden. The
#'   choice depends on the size of the data alone, so a matrix is cut the same way on
#'   every device.
#' @param show_all Draw every cell, however small the text becomes. Default: `FALSE`.
#' @param fontsize Text size in points. `NULL` (the default) fits the text to the device,
#'   with a warning when it comes out smaller than 5 points. See [paint_size()] for the
#'   size of device that a picture needs.
#' @param family Font family. Default: `"mono"`.
#' @param palette Colours to draw with: `"mint"`, `"slate"`, `"warm"` or `"classic"`, or a
#'   named list with a colour for each of `value`, `na`, `special`, `insig`, `label`,
#'   `label2`, `grid`, `outline`, `bg` and `highlight`. `NULL` (the default) uses
#'   `getOption("paintr.palette")`, or `"mint"` if that is not set.
#'
#' @return
#' `paint_matrix()` returns a description of the picture it drew, invisibly. It is a list
#' with the table of drawn `cells`, the `fontsize` in points, whether that was `floored`
#' (smaller than the 5 points that are easy to read), the height of a row `u` and the
#' corner of the drawing `x0` and `y0` in inches, the device's `usr` and `pin`, and the
#' `graph_title`, `graph_subtitle` and `note` as they were drawn. There is no `note` when
#' nothing was left out.
#'
#' `gpaint_matrix()` returns a `ggplot` object.
#'
#' @section How to read a picture:
#' Every value is where it is in the matrix. A missing value is red. Digits after the first
#' `sigfig` are grey. The labels are code: with the name of the matrix in front of it,
#' `[1, ]` gets a row, `[, 2]` gets a column and `[2, 2]` gets a value.
#'
#' \if{html}{\figure{diagram-read.svg}{options: width="600" alt="A matrix with two rows and three columns, with a note on each part. The label beside the first row, [1, ], is code that gets the whole row. The label above the second column, [, 2], gets the whole column. The label in a cell, [2, 2], gets the value. The filled cells are the ones that were highlighted, here row 1. The missing value is red. The digits after the first three are grey."}}
#'
#' \if{html}{\figure{diagram-labels.svg}{options: width="600" alt="Three pictures of the same matrix. In the first, the label [1, ] beside the first row has an outline and the whole row is filled. In the second, the label [, 2] above the second column has an outline and the whole column is filled. In the third, the label [2, 3] in the last cell has an outline and only that cell is filled."}}
#'
#' @section Data that is too big:
#' When there are more rows than `max_rows`, or more columns than `max_cols`, the first and
#' the last ones are drawn, and dots stand for the rest. `show_all = TRUE` draws everything.
#' [paint_size()] tells how large the device then has to be.
#'
#' \if{html}{\figure{diagram-elide.svg}{options: width="600" alt="On the left is a matrix with 12 rows and 8 columns. The cells in its four corners are filled. On the right is what is drawn of it with max_rows = 5 and max_cols = 5: only the cells from the corners, with a row and a column of dots between them. The note below says 8 more rows, 4 more columns."}}
#'
#' @section Adding to the ggplot2 version:
#' The result is a real `ggplot` object, so `+ theme()`, `+ labs()`, `ggsave()` and knitr
#' chunks work as usual. The cells are not geoms, though. They are one custom drawing,
#' because their text is fitted to the device at the moment it is drawn, and each number
#' is drawn in two colours. So:
#'
#' * Scales have no effect on the cells. Use `highlight_area` and `highlight_color` to
#'   fill them.
#' * A geom added on top is placed on a plain 0 to 1 square, not on the cells.
#'
#' @family painters
#' @rdname paint-matrix
#' @export
#' @examples
#' scores <- matrix(c(10, 200, -30, 40, 500, 30, 90, -55, 10), nrow = 3)
#' paint_matrix(scores)
#'
#' # Label each cell with the expression that reaches it
#' paint_matrix(scores, show_indices = "cell")
#'
#' # Label the rows and columns, and highlight a row
#' paint_matrix(scores, show_indices = c("row", "column"), highlight_rows = 2)
#'
#' # Highlight the cells that meet a condition
#' paint_matrix(scores, highlight_area = scores > 50)
#'
#' # Names are drawn when the matrix has them
#' fuel <- matrix(
#'   c(21, 6, 22.8, 4), nrow = 2, byrow = TRUE,
#'   dimnames = list(c("Mazda", "Datsun"), c("mpg", "cyl"))
#' )
#' paint_matrix(fuel)
#'
#' # Names outside the cells, the full expression inside
#' paint_matrix(fuel, show_indices = "cell")
paint_matrix <- function(
    data,
    show_indices = "none",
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
    show_dimnames = "all",
    max_name_chars = 8L,
    highlight_rows = NULL,
    highlight_columns = NULL,
    highlight_locations = NULL) {
  paint_picture("matrix", environment())
}

#' @rdname paint-matrix
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' # The same pictures with ggplot2
#' gpaint_matrix(scores, show_indices = "cell")
#'
#' gpaint_matrix(scores, highlight_area = scores > 50) +
#'   ggplot2::labs(caption = "Scores above 50")
gpaint_matrix <- function(
    data,
    show_indices = "none",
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
    show_dimnames = "all",
    max_name_chars = 8L,
    highlight_rows = NULL,
    highlight_columns = NULL,
    highlight_locations = NULL) {
  gpaint_picture("matrix", environment())
}

#' Describe a matrix as a grid
#'
#' The whole matrix is one formatting unit. See [paint_cells()] for the parts of a grid.
#'
#' @keywords internal
#' @noRd
matrix_grid <- function(data, highlight_area, show_indices, show_dimnames) {
  check_grid_size(data)
  index <- index_lanes(show_indices)
  lanes <- grid_lanes(data, show_dimnames, index$row, index$column)
  list(
    depth = rep(nrow(data), ncol(data)),
    mask = resolve_highlight(highlight_area, dim(data)),
    units = function(at) list(strip_asis(data[at$rows, at$cols, drop = FALSE])),
    subscript = grid_subscript,
    index = index,
    row_names = lanes$nm_row,
    col_names = lanes$nm_col,
    # Whether or not the names are drawn in the margins, they are how to reach a cell.
    cell_names = list(row = axis_names(data, "row"), col = axis_names(data, "column")),
    max_rows = 20L, max_cols = 15L,
    nouns = c("row", "column")
  )
}

#' The expression for a cell, a row or a column of a matrix or data frame
#'
#' @param i,j A row and a column. Leave one out for the expression that takes all of it.
#'
#' @keywords internal
#' @noRd
grid_subscript <- function(i = "", j = "") {
  paste0("[", i, ", ", j, "]")
}

#' Check the size of a matrix or a data frame
#'
#' @keywords internal
#' @noRd
check_grid_size <- function(data) {
  check_size(
    as.double(nrow(data)) * ncol(data),
    paste("The data has", nrow(data), "rows and", ncol(data), "columns")
  )
}
