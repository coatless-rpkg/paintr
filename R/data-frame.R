#' Draw a data frame, with the name and type of each column
#'
#' `paint_data_frame()` draws a data frame with base graphics, on the current device.
#' `gpaint_data_frame()` draws the same picture as a `ggplot` object. `paint_df()` and
#' `gpaint_df()` are shorter names for the two.
#'
#' Each column is formatted on its own, because the columns of a data frame are separate
#' variables: a very large number in one column does not switch the others to scientific
#' notation. A matrix is one variable, and is formatted as one block.
#'
#' A column can have more in a row than one value: it can be a list, or a matrix, as
#' `aggregate()` makes it. A cell of such a column says what is in it, like `<int [3]>` or
#' `<dbl [1 x 2]>`.
#'
#' @param data A data frame.
#' @param show_indices Which index labels to draw: `"none"` (the default), `"row"` for
#'   `[1, ]` beside each row, `"column"` for `[, 1]` above each column, `"cell"` for
#'   `[1, 1]` inside each cell, or `"all"` for all three. Ask for several at once with a
#'   vector, such as `c("row", "column")`. Each label is the expression to type after the
#'   name of the data frame to reach what it labels. Inside a cell, a row with a name of at
#'   most 8 characters goes by it, as in `["Mazda", 1]`. A column goes by its number,
#'   because its name is above it.
#' @param show_types Draw the type of each column, such as `<dbl>` or `<chr>`? Default:
#'   `TRUE`.
#' @param show_names Draw the column names? Default: `TRUE`.
#' @param show_rownames Draw the row names, in a margin on the left? `NULL` (the default)
#'   draws them when the data frame has names of its own. `mtcars` does (`"Mazda RX4"`),
#'   `iris` does not. The margin is a reminder that a row name is not a column:
#'   `mtcars$name` is `NULL`. `show_indices = "row"` takes their place.
#' @param name_align,type_align Where the column names and the types sit over their
#'   column: `"center"` (the default), `"left"` or `"right"`. The values keep an alignment
#'   of their own: numbers line up on the decimal point, text on the left.
#' @param max_rows,max_cols Most rows and columns to draw before the middle is left out.
#'   Defaults: `10` and `10`. A note under the picture says how many are hidden.
#' @inheritParams paint_matrix
#'
#' @return
#' `paint_data_frame()` returns a description of the picture it drew, invisibly. See
#' [paint_matrix()] for what is in it. `gpaint_data_frame()` returns a `ggplot` object.
#'
#' @inheritSection paint_matrix Adding to the ggplot2 version
#'
#' @family painters
#' @rdname paint-data-frame
#' @export
#' @examples
#' flowers <- head(iris, 5)
#' paint_data_frame(flowers)
#'
#' # Highlight a column by name
#' paint_data_frame(flowers, highlight_columns = "Sepal.Width")
#'
#' # Label the rows and columns with the expressions that reach them
#' paint_data_frame(flowers, show_indices = c("row", "column"))
#'
#' # Row names are drawn when the data frame has its own
#' paint_data_frame(head(mtcars, 4))
#'
#' # A long data frame leaves out its middle, and says so
#' paint_data_frame(iris)
paint_data_frame <- function(
    data,
    show_indices = "none",
    highlight_area = NULL,
    highlight_color = NULL,
    graph_title = paste0("Data Object: ", deparse(substitute(data))),
    graph_subtitle = NULL,
    sigfig = 3L,
    subtle_digits = c("insignificant", "rounded", "none"),
    max_chars = 12L,
    max_rows = 10L,
    max_cols = 10L,
    show_all = FALSE,
    fontsize = NULL,
    family = "mono",
    palette = NULL,
    show_types = TRUE,
    show_names = TRUE,
    show_rownames = NULL,
    name_align = c("center", "left", "right"),
    type_align = c("center", "left", "right"),
    highlight_rows = NULL,
    highlight_columns = NULL,
    highlight_locations = NULL) {
  paint_picture("data.frame", environment())
}

#' @rdname paint-data-frame
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' # The same pictures with ggplot2
#' gpaint_data_frame(flowers)
#'
#' gpaint_df(head(mtcars, 4), show_types = FALSE)
gpaint_data_frame <- function(
    data,
    show_indices = "none",
    highlight_area = NULL,
    highlight_color = NULL,
    graph_title = paste0("Data Object: ", deparse(substitute(data))),
    graph_subtitle = NULL,
    sigfig = 3L,
    subtle_digits = c("insignificant", "rounded", "none"),
    max_chars = 12L,
    max_rows = 10L,
    max_cols = 10L,
    show_all = FALSE,
    fontsize = NULL,
    family = "mono",
    palette = NULL,
    show_types = TRUE,
    show_names = TRUE,
    show_rownames = NULL,
    name_align = c("center", "left", "right"),
    type_align = c("center", "left", "right"),
    highlight_rows = NULL,
    highlight_columns = NULL,
    highlight_locations = NULL) {
  gpaint_picture("data.frame", environment())
}

# The aliases are the same functions, not wrappers around them. A wrapper would call the
# painter with its own argument, and title every picture "Data Object: data".

#' @rdname paint-data-frame
#' @export
paint_df <- paint_data_frame

#' @rdname paint-data-frame
#' @export
gpaint_df <- gpaint_data_frame

#' Describe a data frame as a grid
#'
#' Each column is a formatting unit of its own. See [paint_cells()] for the parts of a
#' grid.
#'
#' @keywords internal
#' @noRd
data_frame_grid <- function(data, highlight_area, show_indices, show_names, show_types,
                            show_rownames, max_chars, ellipsis) {
  check_grid_size(data)
  index <- index_lanes(show_indices)
  own_names <- if (has_row_names(data)) axis_names(data, "row")
  if (is.null(show_rownames)) {
    show_rownames <- !is.null(own_names)
  }
  list(
    depth = rep(nrow(data), ncol(data)),
    mask = resolve_highlight(highlight_area, dim(data)),
    units = function(at) {
      Map(function(j, i) column_values(data[[j]], i), at$cols, at$each)
    },
    subscript = grid_subscript,
    index = index,
    row_names = if (isTRUE(show_rownames) && !index$row) axis_names(data, "row"),
    # The column names are in the headings, so inside a cell a column has its number.
    cell_names = list(row = own_names),
    headings = if (isTRUE(show_names)) {
      function(j) truncate_chr(names(data)[j], max_chars, ellipsis)
    },
    types = if (isTRUE(show_types)) {
      function(j) vapply(j, function(k) type_tag(data[[k]]), character(1))
    },
    max_rows = 10L, max_cols = 10L,
    nouns = c("row", "column")
  )
}

#' The values of a column in some of the rows
#'
#' A column can be a matrix or a data frame. `aggregate()` makes one when its function
#' returns several values. Each row of it is then drawn like an element of a list, by its
#' type and size: `x[i]` of a matrix would give its first column, and nothing would tell
#' that there are others.
#'
#' A class can decide otherwise. The times that `survival::Surv()` makes are a matrix
#' underneath, and `x[i]` gives whole rows of it, which are single values to that class.
#'
#' @param x A column of a data frame.
#' @param i The rows.
#'
#' @return What [paint_format()] takes: values of `x`, or a list with a row of `x` in each
#'   element.
#'
#' @keywords internal
#' @noRd
column_values <- function(x, i) {
  x <- strip_asis(x)
  beside <- dim(x)[-1L]
  if (length(beside) == 0L || (prod(beside) == 1L && !is.data.frame(x))) {
    return(x[i])
  }
  if (is.object(x) && !is.data.frame(x) && !is.null(dim(x[i]))) {
    return(x[i])
  }
  whole <- rep(list(TRUE), length(beside))
  lapply(i, function(k) do.call(`[`, c(list(x, k), whole, list(drop = FALSE))))
}
