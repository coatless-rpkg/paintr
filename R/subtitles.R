# The line under the title.
#
# Each default describes the data and not the drawing, so a long data frame still
# reports all of its rows when only ten are drawn. The painters' `graph_subtitle` has
# three meanings, which is why its default is `NULL` and the text is worked out here:
#
#   NULL           describe the data
#   NA or ""       draw no subtitle
#   any string     draw exactly that

#' Apply the three meanings of `graph_subtitle`
#'
#' @param graph_subtitle What the caller passed.
#' @param default The description of the data.
#'
#' @return A string to draw, or `NULL` to draw nothing.
#'
#' @keywords internal
#' @noRd
resolve_subtitle <- function(graph_subtitle, default) {
  if (is.null(graph_subtitle)) {
    graph_subtitle <- default
  }
  if (!has_text(graph_subtitle)) {
    return(NULL)
  }
  as.character(graph_subtitle)[[1L]]
}

#' The class of the data, as the last part of every subtitle
#'
#' @keywords internal
#' @noRd
data_type <- function(data) {
  paste0(" | Data Type: ", paste(class(data), collapse = ", "))
}

#' Describe a vector: its length and class
#'
#' @keywords internal
#' @noRd
vector_subtitle <- function(data) {
  paste0("Length: ", length(data), " elements", data_type(data))
}

#' Describe a matrix or a data frame: its rows, columns and class
#'
#' @keywords internal
#' @noRd
dims_subtitle <- function(data) {
  paste0(
    "Dimensions: ", nrow(data), " rows x ", ncol(data), " columns", data_type(data)
  )
}

#' Describe a list: how many elements, how long they are, and its class
#'
#' The lengths are what set a list apart from a data frame. Elements that share one
#' read "of length 3", others "of length 1 to 4".
#'
#' @keywords internal
#' @noRd
list_subtitle <- function(data) {
  n <- unique(range(lengths(data, use.names = FALSE)))
  paste0(
    "Length: ", length(data), if (length(data) == 1L) " element" else " elements",
    " of length ", paste(n, collapse = " to "), data_type(data)
  )
}

#' Describe an array: its full shape and class
#'
#' A matrix is described as one, so that [paint_array()] and [paint_matrix()] draw the
#' same picture of it.
#'
#' @keywords internal
#' @noRd
array_subtitle <- function(data) {
  if (length(dim(data)) <= 2L) {
    return(dims_subtitle(data))
  }
  paste0("Dimensions: ", paste(dim(data), collapse = " x "), data_type(data))
}
