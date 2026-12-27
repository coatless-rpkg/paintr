# Arrays of three or more dimensions, drawn as one matrix per slice.
#
# All the slices are in one cell table. Drawing each in a panel of its own, with
# `par(mfrow = )` or `layout()`, would fit the text of each panel on its own, and equal
# numbers would come out at different sizes. In one table there is one size.

#' Build the cell table for an array of three or more dimensions
#'
#' A slice is a matrix with a title over it, and is made of the same parts as
#' [paint_cells()] makes a matrix of. The labels differ in two ways.
#'
#' An index has a place for every dimension, with the slice filled in: `[1, , 3]` beside a
#' row and `[1, 2, 3]` inside a cell. `a[1, ]` is an error for an array of three
#' dimensions, and `a[1, , ]` is the first row of every slice, not of the one it would
#' stand beside.
#'
#' Names in the margins are drawn as they are, not as an expression. The expression would
#' repeat the title of the slice beside every row, and the text would shrink to make room
#' for it.
#'
#' The values of all the slices are formatted as one unit, because the array is one
#' variable.
#'
#' @inheritParams paint_cells
#' @param data An array of three or more dimensions.
#' @param max_slices Most slices to draw along each further dimension. The default of 4
#'   draws `Titanic` whole and keeps the text of `UCBAdmissions` easy to read.
#' @param slices_per_row How many slices to draw in a row, or `NULL` for a grid with the
#'   third dimension across and the others down.
#'
#' @return A cell table, as from [paint_cells()], with one more attribute,
#'   `hidden_slices`.
#'
#' @keywords internal
#' @noRd
array_cells <- function(data,
                        highlight_area = NULL,
                        highlight_color = "lemonchiffon",
                        show_indices = "none",
                        show_dimnames = "all",
                        sigfig = 3L,
                        subtle_digits = "insignificant",
                        max_chars = 12L,
                        max_name_chars = 8L,
                        max_dec_width = 13L,
                        max_rows = NULL,
                        max_cols = NULL,
                        max_slices = NULL,
                        slices_per_row = NULL,
                        show_all = FALSE,
                        ellipsis = "...") {
  if (!is.null(slices_per_row) &&
    (!is_number(slices_per_row) || slices_per_row < 1 ||
      slices_per_row != round(slices_per_row))) {
    stop(
      "`slices_per_row` must be a single positive whole number, or NULL to lay the ",
      "slices out in the array's own grid.",
      call. = FALSE
    )
  }
  dims <- dim(data)
  check_size(
    prod(as.double(dims)),
    paste("The array is", paste(dims, collapse = " by "))
  )
  index <- index_lanes(show_indices)
  lanes <- grid_lanes(data, show_dimnames, index$row, index$column)

  # Every slice is laid out alike, under a row for its title. One is placed here, and
  # moved to where each of them goes.
  at <- place_grid(
    rep(dims[[1L]], dims[[2L]]),
    max_rows = if (is.null(max_rows)) 10L else max_rows,
    max_cols = if (is.null(max_cols)) 8L else max_cols,
    show_all = show_all,
    above = 1L + lanes$lane_col, beside = as.integer(lanes$lane_row)
  )
  slices <- place_slices(
    n_across = dims[[3L]], n_down = as.integer(prod(dims[-(1:3)])),
    max_slices = if (is.null(max_slices)) 4L else max_slices,
    show_all = show_all, slices_per_row = slices_per_row,
    height = at$bottom, width = at$right,
    middle_row = at$top + (length(at$rows) - 1L) %/% 2L,
    middle_col = at$left + (length(at$cols) - 1L) %/% 2L
  )

  # The subscripts of every value that is drawn, slice by slice, with a column for each
  # dimension. `level` has the ones that a slice has in common.
  level <- arrayInd(slices$slice, dims[-(1:2)])
  n <- nrow(at$values)
  cell <- cbind(
    at$values$i, at$values$j,
    level[rep(seq_len(nrow(level)), each = n), , drop = FALSE]
  )
  text <- format_units(
    list(as.vector(data[cell])),
    sigfig = sigfig, max_chars = max_chars, max_dec_width = max_dec_width,
    subtle_digits = subtle_digits, ellipsis = ellipsis
  )
  fill <- ifelse(
    resolve_highlight(highlight_area, dims)[cell], highlight_color, "white"
  )
  cell_label <- if (index$cell) {
    subscripts <- lapply(seq_along(dims), function(k) {
      axis_sub(axis_names(data, k), cell[, k], max_name_chars)
    })
    paste0("[", do.call(paste, c(subscripts, sep = ", ")), "]")
  }
  titles <- lapply(seq_len(ncol(level)), function(k) {
    nms <- if (lanes$slice_named) axis_names(data, k + 2L)
    lane_text(
      # `print()` writes a missing name as `<NA>` beside a row, but as `NA` over a slice.
      if (!is.null(nms)) paste(nms), level[, k], as.character,
      bare = TRUE, max_chars = max_name_chars, ellipsis = ellipsis, arg = "max_name_chars"
    )
  })
  titles <- paste0(", , ", do.call(paste, c(titles, sep = ", ")))

  drawn <- lapply(seq_len(nrow(level)), function(s) {
    here <- (s - 1L) * n + seq_len(n)
    rest <- paste(level[s, ], collapse = ", ")
    block <- block_cells(
      at,
      text = text[here, ],
      fill = fill[here],
      row_label = if (lanes$lane_row) {
        lane_text(
          lanes$nm_row, at$rows, function(i) paste0("[", i, ", , ", rest, "]"),
          bare = TRUE, max_chars = max_chars, ellipsis = ellipsis
        )
      },
      col_label = if (lanes$lane_col) {
        lane_text(
          lanes$nm_col, at$cols, function(j) paste0("[, ", j, ", ", rest, "]"),
          bare = TRUE, max_chars = max_name_chars, ellipsis = ellipsis, arg = "max_name_chars"
        )
      },
      row_named = !is.null(lanes$nm_row),
      col_named = !is.null(lanes$nm_col),
      cell_label = cell_label[here],
      ellipsis = ellipsis,
      col_label_row = 2L
    )
    # The title spans the slice, so it can be as wide as the slice and makes no column
    # wider.
    title <- cell_rows(
      "slicelabel",
      row = 1L, col = 1L, col_end = at$right, sig = titles[[s]],
      ink = "grey30", align = "left", size_rel = 0.9
    )
    cells <- rbind(
      title, block$collabel, block$rowlabel, block$value, block$cellindex,
      outline_cell(at$top, at$left, at$bottom, at$right), block$ellipsis
    )
    cells$row <- cells$row + slices$down[[s]]
    cells$row_end <- cells$row_end + slices$down[[s]]
    cells$col <- cells$col + slices$right[[s]]
    cells$col_end <- cells$col_end + slices$right[[s]]
    cells
  })
  out <- do.call(
    rbind, c(drawn, list(gap_cells(slices$gaps$row, slices$gaps$col, ellipsis)))
  )

  rownames(out) <- NULL
  attr(out, "n_row") <- slices$n_row
  attr(out, "n_col") <- slices$n_col
  attr(out, "hidden_rows") <- at$hidden_rows
  attr(out, "hidden_cols") <- at$hidden_cols
  attr(out, "hidden_slices") <- slices$hidden
  attr(out, "note") <- elide_note(
    at$hidden_rows, at$hidden_cols,
    hidden_slices = slices$hidden
  )
  out
}

#' Choose which slices of an array to draw, and where
#'
#' Without `slices_per_row` the place of a slice says where it is in the data: the third
#' dimension runs across and the others run down. So the slices of a three-dimensional
#' array are always in one row. In several, they would look like an array of four
#' dimensions.
#'
#' With `slices_per_row` they are laid out in reading order, and only their titles say
#' where they are in the data.
#'
#' @param n_across,n_down How many slices the third dimension has, and how many the
#'   dimensions after it have together.
#' @param height,width Size of one slice with its title and labels, in cells.
#' @param middle_row,middle_col A cell in the middle of a slice, to put a `"..."` level
#'   with it.
#'
#' @return A list: `slice`, the number of each slice that is drawn, in the order that
#'   `print()` lists them; `down` and `right`, how far to move it from the top left;
#'   `gaps`, a data frame with the `row` and `col` of every `"..."`; `n_row` and `n_col`,
#'   the size of the drawing; and `hidden`, how many slices are not drawn.
#'
#' @keywords internal
#' @noRd
place_slices <- function(n_across, n_down, max_slices, show_all, slices_per_row,
                         height, width, middle_row, middle_col) {
  # There is an empty column between two slices. Between two rows of them there is none,
  # because the row of titles is space enough.
  if (!is.null(slices_per_row)) {
    seen <- elide_slices(n_across * n_down, max_slices, show_all)
    n_place <- length(seen$keep) + !is.na(seen$gap)
    per_row <- as.integer(min(slices_per_row, n_place))
    down <- function(place) (place - 1L) %/% per_row * height
    right <- function(place) (place - 1L) %% per_row * (width + 1L)
    place <- drawn_pos(seen$keep, seen$gap)
    gaps <- data.frame(row = down(seen$gap) + middle_row, col = right(seen$gap) + middle_col)
    return(list(
      slice = seen$keep, down = down(place), right = right(place),
      gaps = gaps[!is.na(gaps$row), ],
      n_row = down(n_place) + height, n_col = right(per_row) + width,
      hidden = seen$hidden
    ))
  }

  across <- elide_slices(n_across, max_slices, show_all)
  down <- elide_slices(n_down, max_slices, show_all)
  x <- slice_offsets(across, width, space = 1L)
  y <- slice_offsets(down, height, space = 0L)
  gaps <- rbind(
    data.frame(row = y$at + middle_row, col = x$gap + 1L),
    data.frame(row = y$gap + 1L, col = x$at + middle_col)
  )
  list(
    slice = as.integer(outer(across$keep, (down$keep - 1L) * n_across, `+`)),
    down = rep(y$at, each = length(x$at)),
    right = rep(x$at, times = length(y$at)),
    gaps = gaps[!is.na(gaps$row) & !is.na(gaps$col), ],
    n_row = y$end, n_col = x$end,
    hidden = n_across * n_down - length(across$keep) * length(down$keep)
  )
}

#' How far to move the slices along one direction
#'
#' @param axis Which of them are drawn, from [elide_slices()].
#' @param size Size of one slice in this direction, in cells.
#' @param space Empty cells between two of them.
#'
#' @return A list: `at`, how far to move each slice; `gap`, how far to move the `"..."`,
#'   which takes up a single cell, or `NA`; and `end`, the last cell in use.
#'
#' @keywords internal
#' @noRd
slice_offsets <- function(axis, size, space) {
  sizes <- rep(size, length(axis$keep) + !is.na(axis$gap))
  if (!is.na(axis$gap)) {
    sizes[[axis$gap]] <- 1L
  }
  start <- cumsum(c(0L, sizes + space))
  list(
    at = start[drawn_pos(axis$keep, axis$gap)],
    gap = start[axis$gap],
    end = start[[length(start)]] - space
  )
}

#' Choose which slices to draw along one direction
#'
#' With room for one, the first slice is drawn and the note counts the others. A `"..."`
#' on its own would show nothing of the data.
#'
#' @keywords internal
#' @noRd
elide_slices <- function(n, max_slices, show_all) {
  out <- elide_axis(n, max_slices, show_all, "max_slices")
  if (length(out$keep) == 0L) {
    out <- list(keep = 1L, gap = NA_integer_, hidden = n - 1L)
  }
  out
}
