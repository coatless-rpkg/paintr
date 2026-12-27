# Leaving out the middle.
#
# Data that is too large to draw keeps its first and last rows and columns, and a "..."
# stands in for the rest. The choice depends on the size of the data alone, never on its
# values or on the device, so the same data is cut in the same place everywhere. It is
# made before anything is formatted, so a hidden value cannot change how the visible ones
# are written.

#' Choose which of `n` rows or columns to draw
#'
#' Both ends are kept, because the corners of a matrix say the most about it.
#'
#' @param n How many there are.
#' @param max_n Most that may be drawn, counting the `"..."` as one. `Inf` draws them all.
#' @param arg What the caller knows `max_n` as, for the error message.
#'
#' @return A list: `keep`, the ones to draw; `gap`, the drawn position of the `"..."`, or
#'   `NA` when nothing is left out; and `hidden`, how many are left out.
#'
#' @keywords internal
#' @noRd
elide_index <- function(n, max_n, arg = "max_n") {
  if (!is_number(n) || n < 0) {
    stop("`n` must be a single non-negative number.")
  }
  if (!is_number(max_n) || max_n < 1) {
    stop("`", arg, "` must be a single number of at least 1.", call. = FALSE)
  }
  n <- as.integer(n)
  if (n <= max_n) {
    return(list(keep = seq_len(n), gap = NA_integer_, hidden = 0L))
  }

  n_keep <- as.integer(max_n) - 1L
  n_head <- as.integer(ceiling(n_keep / 2))
  n_tail <- n_keep - n_head
  list(
    keep = c(seq_len(n_head), n - n_tail + seq_len(n_tail)),
    gap = n_head + 1L,
    hidden = n - n_keep
  )
}

#' Choose what to draw along one axis, unless everything is to be drawn
#'
#' @keywords internal
#' @noRd
elide_axis <- function(n, max_n, show_all, arg = "max_n") {
  if (isTRUE(show_all)) {
    return(list(keep = seq_len(n), gap = NA_integer_, hidden = 0L))
  }
  elide_index(n, max_n, arg)
}

#' Drawn position of each kept row or column
#'
#' They are drawn in order, stepping over the place of the `"..."`.
#'
#' @param keep,gap From [elide_index()].
#'
#' @return An integer vector as long as `keep`.
#'
#' @keywords internal
#' @noRd
drawn_pos <- function(keep, gap) {
  p <- seq_along(keep)
  if (!is.na(gap)) {
    p <- p + (p >= gap)
  }
  as.integer(p)
}

#' The note that says how much is hidden
#'
#' It counts in the words of the structure. A vector has elements, a list has elements that
#' hold values, and only a matrix or a data frame has rows and columns, although all of
#' them are drawn on a grid.
#'
#' @param hidden_rows,hidden_cols How many rows and columns of the grid are not drawn.
#' @param is_vec Is this a vector? It is cut in one direction only, so the two counts are
#'   added and called elements.
#' @param nouns What a row and a column of the grid are called.
#' @param hidden_slices How many slices of an array are not drawn, over all dimensions.
#'
#' @return A string such as `"# 18 more rows, 1 more column"`, or `NA` when everything is
#'   drawn.
#'
#' @keywords internal
#' @noRd
elide_note <- function(hidden_rows, hidden_cols, is_vec = FALSE,
                       nouns = c("row", "column"), hidden_slices = 0L) {
  if (isTRUE(is_vec)) {
    hidden <- hidden_rows + hidden_cols
    nouns <- "element"
  } else {
    hidden <- c(hidden_rows, hidden_cols, hidden_slices)
    nouns <- c(nouns, "slice")
  }
  if (all(hidden <= 0L)) {
    return(NA_character_)
  }
  parts <- paste0(hidden, " more ", nouns, ifelse(hidden == 1L, "", "s"))
  paste("#", paste(parts[hidden > 0L], collapse = ", "))
}
