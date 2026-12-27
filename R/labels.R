# The labels around the cells, and inside them.
#
# A label is the expression you would type after the name of the data to reach what it
# labels: `[2, ]` beside the second row of a matrix, `["Mazda RX4", ]` beside a row that
# has a name, `[2, 3]` inside a cell. Each side of the drawing has room for one kind of
# label. When indices are asked for on a side, they take the place of the names there.

# Which labels to draw ----------------------------------------------------------

#' Check an argument that takes any number of kinds of label
#'
#' `match.arg()` takes one value, and these arguments take several: with
#' `show_indices = c("row", "column")` both are drawn. `"none"` next to another value has
#' no effect.
#'
#' @param x What the caller passed.
#' @param valid The values it may contain.
#' @param arg The name of the argument, for the error message.
#' @param example Two values to show together in the error message.
#'
#' @return `x`, when it is valid.
#'
#' @keywords internal
#' @noRd
check_lanes <- function(x, valid, arg, example = c("row", "column")) {
  if (is.character(x) && length(x) > 0L && !anyNA(x) && all(x %in% valid)) {
    return(x)
  }
  got <- if (length(x) == 0L) {
    "empty"
  } else if (is.character(x)) {
    paste0("'", x, "'", collapse = ", ")
  } else {
    paste0("a length-", length(x), " ", class(x)[1L])
  }
  listed <- paste0("'", valid, "'")
  listed[[length(listed)]] <- paste("or", listed[[length(listed)]])
  stop(
    "`", arg, "` must be one or more of ", paste(listed, collapse = ", "),
    ", but it was ", got, ". Ask for several at once with a vector, ",
    "such as c(\"", example[[1L]], "\", \"", example[[2L]], "\").",
    call. = FALSE
  )
}

#' Check `show_indices` for a matrix, a data frame or an array
#'
#' @keywords internal
#' @noRd
check_show_indices <- function(show_indices) {
  check_lanes(show_indices, c("none", "cell", "row", "column", "all"), "show_indices")
}

#' Which index labels does `show_indices` ask for?
#'
#' @return A list of three flags: `row`, `column` and `cell`.
#'
#' @keywords internal
#' @noRd
index_lanes <- function(show_indices) {
  show_indices <- check_show_indices(show_indices)
  asked <- function(what) any(show_indices %in% c(what, "all"))
  list(row = asked("row"), column = asked("column"), cell = asked("cell"))
}

#' What to draw beside and above a matrix, or a slice of an array
#'
#' @param data A matrix or an array.
#' @param show_dimnames What the caller passed.
#' @param idx_row,idx_col Are index labels asked for on this side?
#'
#' @return A list: `nm_row` and `nm_col`, the names to draw or `NULL`; `lane_row` and
#'   `lane_col`, whether there is anything to draw on that side; and `slice_named`,
#'   whether the titles of slices use names.
#'
#' @keywords internal
#' @noRd
grid_lanes <- function(data, show_dimnames, idx_row, idx_col) {
  show_dimnames <- check_lanes(
    show_dimnames, c("none", "row", "column", "slice", "all"), "show_dimnames"
  )
  asked <- function(what) any(show_dimnames %in% c(what, "all"))
  nm_row <- if (asked("row") && !idx_row) axis_names(data, "row")
  nm_col <- if (asked("column") && !idx_col) axis_names(data, "column")
  list(
    nm_row = nm_row,
    nm_col = nm_col,
    lane_row = idx_row || !is.null(nm_row),
    lane_col = idx_col || !is.null(nm_col),
    slice_named = asked("slice")
  )
}

# A name is part of the data, so it is drawn in black. An index describes the drawing, so
# it is grey and a little smaller.
lane_ink <- function(named) if (named) "black" else "grey40"
lane_size <- function(named) if (named) 0.9 else 0.8

# Names -------------------------------------------------------------------------

#' The names along one axis of the data
#'
#' @param data A vector, matrix, data frame or array.
#' @param axis `"row"`, `"column"`, or the number of a dimension. A vector has one axis
#'   and gives its names whatever is asked for.
#'
#' @return A character vector, or `NULL` when there are none. The column names of a data
#'   frame are not returned, because they are drawn as headings and would appear twice.
#'
#' @keywords internal
#' @noRd
axis_names <- function(data, axis = c("row", "column")) {
  if (!is.numeric(axis)) {
    axis <- match(match.arg(axis), c("row", "column"))
  }
  if (is.data.frame(data)) {
    return(if (axis == 1) as.character(attr(data, "row.names")))
  }
  if (is.null(dim(data))) {
    return(names(data))
  }
  # Asking for more dimensions than there are is out of bounds, not `NULL`.
  if (axis <= length(dimnames(data))) dimnames(data)[[axis]]
}

#' Does a data frame have row names of its own?
#'
#' `mtcars` does. `iris` does not: its row names are the numbers 1 to 150, which say
#' nothing about the data. `iris[c(50, 100), ]` does, because its `50` and `100` tell
#' where the rows came from.
#'
#' `.row_names_info()` answers for a data frame that was never subsetted. After
#' `head(iris)` the automatic names are stored as ordinary ones, so they are compared with
#' the row numbers, as text because either side can be.
#'
#' @keywords internal
#' @noRd
has_row_names <- function(data) {
  .row_names_info(data) > 0L &&
    !identical(as.character(attr(data, "row.names")), as.character(seq_len(nrow(data))))
}

#' Names as text, with a missing one written as `print()` writes it
#'
#' No cell of the table may hold a true `NA`, because the renderers skip it.
#'
#' @param x A character vector, or `NULL`.
#'
#' @keywords internal
#' @noRd
normalize_names <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  x <- as.character(x)
  x[is.na(x)] <- "<NA>"
  x
}

# The text of a label -------------------------------------------------------------

#' Quote a name, to use it as a subscript
#'
#' A quote or a backslash in the name gets a backslash before it, as in R code.
#'
#' @keywords internal
#' @noRd
accessor_quote <- function(x) {
  paste0("\"", gsub("([\"\\\\])", "\\\\\\1", x), "\"")
}

#' The labels in a margin: names when there are any, positions otherwise
#'
#' A long name is cut short before it is quoted, so that the quotes and brackets around it
#' are always complete.
#'
#' @param nms The names of the whole axis, or `NULL`.
#' @param at The positions to label.
#' @param subscript Turns a position or a quoted name into the expression to draw.
#' @param bare Draw a name as it is, not as an expression?
#' @param max_chars,ellipsis,arg How to cut a long name short. See [truncate_chr()].
#'
#' @return A character vector as long as `at`.
#'
#' @keywords internal
#' @noRd
lane_text <- function(nms, at, subscript, bare = FALSE, max_chars = 8L, ellipsis = "...",
                      arg = "max_chars") {
  if (is.null(nms)) {
    return(subscript(at))
  }
  short <- truncate_chr(normalize_names(nms[at]), max_chars, ellipsis, arg)
  if (bare) short else subscript(accessor_quote(short))
}

#' One subscript of the expression inside a cell
#'
#' This expression has to work when it is typed, so a name is used only when it can be
#' drawn whole, and when it gets this cell. An empty name gets nothing, and a name that is
#' used twice gets the first of the two. Otherwise the position is drawn, which always
#' works. In the margin a name that is cut short still tells one row from another, so there
#' it is kept.
#'
#' @param nms The names of the whole axis, or `NULL`.
#' @param at The position of each cell along the axis.
#' @param max_chars Longest name to use.
#'
#' @return A character vector as long as `at`.
#'
#' @keywords internal
#' @noRd
axis_sub <- function(nms, at, max_chars = 8L) {
  out <- as.character(at)
  if (!is.null(nms)) {
    nms <- as.character(nms)
    nm <- nms[at]
    works <- !is.na(nm) & nzchar(nm) & !nm %in% nms[duplicated(nms)]
    whole <- nchar(nm, type = "chars") <= max_chars & !grepl("[[:cntrl:]]", nm)
    out[works & whole] <- accessor_quote(nm[works & whole])
  }
  out
}
