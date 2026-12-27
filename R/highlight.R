#' Mark the cells to highlight
#'
#' These functions build the `TRUE`/`FALSE` mask that the painters take as
#' `highlight_area`. `highlight_data()` marks rows, columns and single cells in one call.
#' The other three each do one of those.
#'
#' A mask is an ordinary logical object, so these functions are not the only way to make
#' one. `x > 5` is a mask too, and masks can be combined with `&`, `|` and `!`.
#'
#' \if{html}{\figure{diagram-mask.svg}{options: width="600" alt="Three pictures from top to bottom, with arrows between them. The first is the matrix m, which holds 8, 1 and 9 above 3, 5 and 4. The second is m > 4, with TRUE where the value is larger than 4 and FALSE where it is not. The third is m again, with the cells filled that hold 8, 9 and 5."}}
#'
#' For one selection there is a shorter way. The painters take it directly, as
#' `highlight_rows`, `highlight_columns` or `highlight_locations`.
#'
#' @param x The data that will be drawn. Anything that a painter draws can be
#'   highlighted, and anything else is an error.
#' @param rows,columns Rows and columns to mark. Give their numbers, their names, or a
#'   logical vector. Negative numbers mark all but those.
#' @param locations Single cells to mark.
#'
#'   * For a matrix, a data frame or a list, a matrix with two columns: the row and the
#'     column of each cell. A plain vector counts the cells down the columns, as `x[5]`
#'     does for a matrix.
#'   * For an array, a matrix with one column for each dimension.
#'   * For a vector, the positions.
#' @param ... Not used.
#'
#' @return
#' A logical object with the shape of `x`, which is `TRUE` where a cell is marked:
#'
#' * a vector as long as `x`, for a vector;
#' * a matrix, for a matrix or a data frame;
#' * an array, for an array;
#' * a matrix with a column for each element, for a list. It has as many rows as the
#'   longest element has values.
#'
#' @section What a row and a column are:
#' * In a **list**, the columns are the elements, because that is how [paint_list()] draws
#'   them. `columns` marks whole elements, by number or by name, and `rows` marks a
#'   position in every element.
#' * In an **array**, `rows` and `columns` mark that row or column of every slice.
#' * In a **vector** there is only one direction, and both mark elements.
#'
#' @family highlighters
#' @seealso The painters that use a mask, such as [paint_matrix()] and
#'   [paint_data_frame()].
#' @rdname highlight-data
#' @export
#' @examples
#' scores <- matrix(c(12, 48, 31, 95, 60, 77), nrow = 2)
#'
#' # Rows, columns, or single cells
#' highlight_rows(scores, 1)
#' highlight_columns(scores, 2:3)
#' highlight_locations(scores, rbind(c(1, 2), c(2, 3)))
#'
#' # Several at once: everything that any of them selects
#' highlight_data(scores, rows = 1, columns = 3)
#'
#' # Give the mask to a painter
#' paint_matrix(scores, highlight_area = highlight_data(scores, rows = 1, columns = 3))
#'
#' # Or skip it, when a selection is all you need
#' paint_matrix(scores, highlight_rows = 1)
#'
#' # A comparison is a mask as well
#' paint_matrix(scores, highlight_area = scores > 50)
#'
#' # Rows and columns can be named
#' flowers <- iris[c(1, 51, 101), ]
#' highlight_data(flowers, rows = "51", columns = "Species")
#'
#' # In a vector the positions are enough
#' highlight_locations(c(3, NA, -1, 2), c(2, 4))
#'
#' # In an array a single cell has one number for each dimension
#' cube <- array(1:12, dim = c(2, 3, 2))
#' highlight_locations(cube, rbind(c(1, 2, 1), c(2, 3, 2)))
highlight_data <- function(x, rows = NULL, columns = NULL, locations = NULL, ...) {
  UseMethod("highlight_data")
}

# One method, which asks the questions that the painters ask. A method for each class
# would answer differently from them for an object that has a class of its own, such as a
# `noquote` matrix or a `difftime`.
#' @export
#' @noRd
highlight_data.default <- function(x, rows = NULL, columns = NULL, locations = NULL, ...) {
  if (is_paint_vector(x)) {
    return(highlight_vector(length(x), names(x), rows, columns, locations))
  }
  if (is.data.frame(x)) {
    return(highlight_grid(dim(x), list(rownames(x), names(x)), rows, columns, locations))
  }
  if (is.matrix(x) || is_paint_array(x)) {
    return(highlight_grid(dim(x), dimnames(x), rows, columns, locations))
  }
  if (is_paint_list(x)) {
    if (length(x) == 0L) {
      stop("Cannot paint an empty data structure.", call. = FALSE)
    }
    # The positions in an element have no names.
    size <- c(list_mask_rows(x), length(x))
    return(highlight_grid(size, list(NULL, names(x)), rows, columns, locations))
  }
  if (is.atomic(x) && length(dim(x)) == 1L) {
    stop(
      "Cannot highlight ", class(x)[1L], " data with 1 dimension: paintr draws nothing ",
      "with fewer than two.",
      call. = FALSE
    )
  }
  stop(
    "We currently do not support the data structure of: ", paste(class(x), collapse = ", "),
    call. = FALSE
  )
}

#' @rdname highlight-data
#' @export
highlight_rows <- function(x, rows = NULL) {
  highlight_data(x, rows = rows)
}

#' @rdname highlight-data
#' @export
highlight_columns <- function(x, columns = NULL) {
  highlight_data(x, columns = columns)
}

#' @rdname highlight-data
#' @export
highlight_locations <- function(x, locations = NULL) {
  highlight_data(x, locations = locations)
}

# From a selection to a mask ----------------------------------------------------

#' Mark elements of a vector
#'
#' @param n,nms The length of the vector and its names.
#' @param rows,columns,locations What the caller passed. In a vector they mean the same.
#'
#' @return A logical vector of length `n`.
#'
#' @keywords internal
#' @noRd
highlight_vector <- function(n, nms, rows, columns, locations) {
  if (!is.null(dim(locations))) {
    stop(
      "The cells to highlight must be a vector of positions when the data is a vector.",
      call. = FALSE
    )
  }
  marked <- lapply(list(locations, rows, columns), highlight_index, n, nms, "element")
  seq_len(n) %in% unlist(marked)
}

#' Mark rows, columns and single cells of anything that has them
#'
#' @param dims,names The size of the data and the names along each dimension, as `dim()`
#'   and `dimnames()` return them.
#' @param rows,columns,locations What the caller passed.
#'
#' @return A logical matrix or array with dimensions `dims`.
#'
#' @keywords internal
#' @noRd
highlight_grid <- function(dims, names, rows, columns, locations) {
  if (is.null(names)) {
    names <- vector("list", length(dims))
  }
  mask <- array(FALSE, dim = dims)
  if (!is.null(locations)) {
    mask[highlight_points(locations, dims, names)] <- TRUE
  }
  # With more than two dimensions, this marks the row or column of every slice.
  marked <- highlight_index(rows, dims[[1L]], names[[1L]], "row")
  mask[slice.index(mask, 1L) %in% marked] <- TRUE
  marked <- highlight_index(columns, dims[[2L]], names[[2L]], "column")
  mask[slice.index(mask, 2L) %in% marked] <- TRUE
  mask
}

#' Turn a selection of rows, columns or elements into positions
#'
#' @param idx What the caller passed: numbers, names, a logical vector, or `NULL` for
#'   nothing. An `NA` in a logical vector counts as `FALSE`, as it does in a mask.
#' @param n How many there are to select from.
#' @param nms Their names, or `NULL`.
#' @param what `"row"`, `"column"` or `"element"`, for the error messages.
#'
#' @return An integer vector of positions from 1 to `n`.
#'
#' @keywords internal
#' @noRd
highlight_index <- function(idx, n, nms = NULL, what = "row") {
  if (is.factor(idx)) {
    idx <- as.character(idx)
  }
  if (length(idx) == 0L) {
    return(integer(0))
  }

  if (is.logical(idx)) {
    if (length(idx) > n) {
      stop(
        "The logical ", what, " selection is longer than the data: ", length(idx),
        " values were given, but there are only ", n, ".",
        call. = FALSE
      )
    }
    return(which(rep_len(idx, n)))
  }
  if (is.character(idx)) {
    return(match_names(idx, nms, what))
  }

  if (!is.numeric(idx)) {
    stop(
      "The ", what, " selection must be numeric, character, or logical, not: ",
      class(idx)[1L],
      call. = FALSE
    )
  }
  if (anyNA(idx)) {
    stop("The ", what, " selection must not contain NA.", call. = FALSE)
  }
  if (any(idx < 0) && any(idx > 0)) {
    stop(
      "The ", what, " selection cannot mix positive and negative values.",
      call. = FALSE
    )
  }
  if (any(idx > n)) {
    stop(
      "The ", what, " selection is out of range: the data has ", n, " ", what,
      "s, but ", max(idx), " was requested.",
      call. = FALSE
    )
  }
  seq_len(n)[idx]
}

#' Turn single cells into an index for the mask
#'
#' @param locations What the caller passed.
#' @param dims,names As in [highlight_grid()].
#'
#' @return A matrix with a row for each cell and a column for each dimension, or a vector
#'   that counts the cells down the columns.
#'
#' @keywords internal
#' @noRd
highlight_points <- function(locations, dims, names) {
  if (is.data.frame(locations)) {
    locations <- as.matrix(locations)
  }
  two <- length(dims) == 2L
  if (two && is.null(dim(locations))) {
    return(highlight_position(locations, prod(dims), NULL, "cell"))
  }
  if (!is.matrix(locations) || ncol(locations) != length(dims)) {
    stop(
      "The cells to highlight must be a matrix with ",
      if (two) {
        "two columns, the row and the column of each cell."
      } else {
        paste(length(dims), "columns, one coordinate per dimension.")
      },
      call. = FALSE
    )
  }
  what <- if (two) c("row", "column") else paste("dimension", seq_along(dims))
  at <- lapply(seq_along(dims), function(k) {
    highlight_position(locations[, k], dims[[k]], names[[k]], what[[k]])
  })
  do.call(cbind, at)
}

#' Turn one coordinate of some cells into positions
#'
#' Stricter than [highlight_index()]. A cell is in the data or it is not, so there are no
#' negative numbers and no logical vectors.
#'
#' @inheritParams highlight_index
#' @param pos The coordinate of each cell: numbers or names.
#'
#' @return An integer vector as long as `pos`.
#'
#' @keywords internal
#' @noRd
highlight_position <- function(pos, n, nms = NULL, what = "row") {
  if (is.factor(pos)) {
    pos <- as.character(pos)
  }
  if (is.character(pos)) {
    return(match_names(pos, nms, what))
  }
  if (!is.numeric(pos)) {
    stop(
      "The ", what, " coordinate of a point must be numeric or a name, not: ",
      class(pos)[1L],
      call. = FALSE
    )
  }
  if (anyNA(pos)) {
    stop("The ", what, " coordinate of a point must not contain NA.", call. = FALSE)
  }
  outside <- pos[pos < 1 | pos > n]
  if (length(outside) > 0L) {
    stop(
      "A point falls outside the data: its ", what, " coordinate must be between 1 and ",
      n, ", but ", outside[[1L]], " was requested.",
      call. = FALSE
    )
  }
  as.integer(pos)
}

#' Look up the positions of names
#'
#' @keywords internal
#' @noRd
match_names <- function(wanted, nms, what) {
  if (is.null(nms)) {
    stop("Cannot select by name, because the data has no ", what, " names.", call. = FALSE)
  }
  at <- match(wanted, nms)
  if (anyNA(at)) {
    stop(
      "Unknown ", what, " name: ", paste(wanted[is.na(at)], collapse = ", "),
      call. = FALSE
    )
  }
  at
}
