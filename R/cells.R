# The cell table: everything that is drawn, as one data frame.
#
# There is a row for each piece of the drawing: a value, a label, a heading, a "...", a
# border. It says what the text is, where it goes and how it looks, so a renderer only has
# to draw it. The table does not depend on the device. Fitting it to one is the business
# of `paint_resolve()`.
#
# `paint_cells()` builds the table. It sees every structure as a grid, which is described
# by a function that sits next to the painter: `vector_grid()`, `matrix_grid()`,
# `data_frame_grid()` and `list_grid()`. What is common to all of them is in this file. An
# array of three or more dimensions is several grids, and is built by `array_cells()`.

# One piece of the drawing ------------------------------------------------------

#' Rows of the cell table
#'
#' Every row is made here, so every table has the same columns. Arguments are recycled to
#' the number of positions.
#'
#' @param kind What the cell is: `"value"`, `"cellindex"`, `"rowlabel"`, `"collabel"`,
#'   `"header"`, `"type"`, `"slicelabel"`, `"ellipsis"`, `"outline"` or `"headerband"`.
#' @param row,col Where it is drawn, counting from the top left. If either is empty there
#'   is nothing to draw.
#' @param row_end,col_end Where it ends, for a cell that covers more than one.
#' @param i,j Which value of the data it is about, or `NA`.
#' @param fmt_group Number of the unit that the value was formatted in. Columns that hold
#'   the same unit are drawn equally wide.
#' @param sig,insig The text: the part in full ink, and the grey digits after it.
#' @param head,tail The same text, split at the decimal point to line numbers up.
#' @param ink,fill,border Colours, before the palette is applied. `NA` draws nothing.
#' @param lwd Weight of the border. Heavier borders are drawn on top.
#' @param align `"left"`, `"center"`, `"right"` or `"decimal"`.
#' @param fontface `"plain"` or `"bold"`.
#' @param size_rel Size of the text, relative to a value.
#' @param dy_rel How far above the centre of the cell to draw the text, in row heights.
#' @param fit Does the text have to fit? When `TRUE` it can make all the text smaller.
#' @param radius Radius of the corners, relative to the palette's.
#'
#' @return A data frame, or `NULL` when there is nothing to draw.
#'
#' @keywords internal
#' @noRd
cell_rows <- function(kind, row, col, row_end = row, col_end = col,
                      i = NA_integer_, j = NA_integer_, fmt_group = NA_integer_,
                      sig = "", insig = "", head = sig, tail = "",
                      ink = "black", fill = NA_character_, border = NA_character_,
                      lwd = 1, align = "center", fontface = "plain",
                      size_rel = 1, dy_rel = 0, fit = TRUE, radius = 0) {
  if (length(row) == 0L || length(col) == 0L) {
    return(NULL)
  }
  columns <- list(
    i = as.integer(i), j = as.integer(j),
    row = as.integer(row), col = as.integer(col),
    row_end = as.integer(row_end), col_end = as.integer(col_end),
    fmt_group = as.integer(fmt_group),
    sig = as.character(sig), insig = as.character(insig),
    head = as.character(head), tail = as.character(tail),
    ink = ink, fill = fill, border = border, lwd = as.double(lwd),
    align = align, fontface = fontface,
    size_rel = as.double(size_rel), dy_rel = as.double(dy_rel),
    fit = fit, radius = as.double(radius),
    kind = kind
  )
  # `data.frame()` would check every column, which takes longer than all the rest of
  # building a table.
  list2DF(lapply(columns, rep_len, max(length(row), length(col))))
}

# The index inside a cell sits this far below the centre, in row heights.
# `stacked_fontsize()` makes the text small enough for the two not to touch, and is tuned
# to this number.
cellindex_dy <- -0.3

# Weight of the border around a block, where the border of a cell is 1.
outline_lwd <- 2

#' The border around a block of cells
#'
#' @keywords internal
#' @noRd
outline_cell <- function(top, left, bottom, right) {
  cell_rows(
    "outline",
    row = top, col = left, row_end = bottom, col_end = right,
    border = "black", lwd = outline_lwd, fit = FALSE
  )
}

#' The heavy border around the values, and the band behind the headings
#'
#' @param at From [place_grid()].
#' @param header_row The row with the headings, to draw them as part of the block, or
#'   `NULL` to put the border around the values alone.
#'
#' @keywords internal
#' @noRd
border_cells <- function(at, header_row = NULL) {
  if (is.null(header_row)) {
    return(outline_cell(at$top, at$left, at$bottom, at$right))
  }
  rbind(
    outline_cell(header_row, at$left, at$bottom, at$right),
    # The band has no border and weight 0, so it is drawn before everything else.
    cell_rows(
      "headerband",
      row = header_row, col = at$left, row_end = at$top - 1L, col_end = at$right,
      fill = "headerband", lwd = 0, fit = FALSE, radius = 1
    )
  )
}

#' The `"..."` where something is left out
#'
#' @keywords internal
#' @noRd
gap_cells <- function(row, col, ellipsis) {
  cell_rows("ellipsis", row = row, col = col, sig = ellipsis, ink = "grey50", fit = FALSE)
}

# One block of cells ------------------------------------------------------------

#' Choose which values of a grid to draw, and where
#'
#' @param depth How many values there are in each column.
#' @param max_rows,max_cols,show_all When to leave out the middle.
#' @param above,beside How many rows above the values, and columns to their left, are
#'   taken up by labels.
#' @param step Distance from one column to the next. `2` leaves an empty one in between.
#'
#' @return A list:
#'   \describe{
#'     \item{`values`}{A data frame with a row for each value that is drawn, column by
#'       column: its place in the data, `i` and `j`, and in the drawing, `row` and `col`.}
#'     \item{`rows`, `cols`}{Which rows and columns of the data are drawn, and `row_at` and
#'       `col_at`, where.}
#'     \item{`each`}{The rows that are drawn of each drawn column.}
#'     \item{`gaps`}{A data frame with the `row` and `col` of every `"..."`.}
#'     \item{`top`, `left`, `bottom`, `right`}{The corners of the block of values.}
#'     \item{`hidden_rows`, `hidden_cols`}{How many rows and columns are left out, and
#'       `hidden_each`, how many values of each drawn column.}
#'   }
#'
#' @keywords internal
#' @noRd
place_grid <- function(depth, max_rows, max_cols, show_all,
                       above = 0L, beside = 0L, step = 1L) {
  rows <- elide_axis(max(depth), max_rows, show_all, "max_rows")
  cols <- elide_axis(length(depth), max_cols, show_all, "max_cols")
  # Every column is asked on its own, because in a list a short one beside a long one has
  # nothing to hide. Columns that do hide something are cut in the same place.
  each <- lapply(depth[cols$keep], elide_axis, max_n = max_rows, show_all = show_all)

  row_at <- function(e) drawn_pos(e$keep, e$gap) + above
  col_at <- function(place) beside + (place - 1L) * step + 1L
  top <- above + 1L
  left <- beside + 1L
  bottom <- above + length(rows$keep) + !is.na(rows$gap)
  right <- col_at(length(cols$keep) + !is.na(cols$gap))

  keep <- lapply(each, `[[`, "keep")
  at <- col_at(drawn_pos(cols$keep, cols$gap))
  column <- rep(seq_along(keep), lengths(keep))
  values <- data.frame(
    i = as.integer(unlist(keep)),
    j = cols$keep[column],
    row = as.integer(unlist(lapply(each, row_at))),
    col = at[column]
  )

  # A "..." in each column that hides a row, beside them in the margin, and all the way
  # down where columns are hidden.
  down <- if (!is.na(cols$gap)) seq.int(top, bottom)
  gaps <- data.frame(
    row = c(
      if (beside > 0L) rows$gap + above,
      vapply(each, `[[`, integer(1), "gap") + above,
      down
    ),
    col = c(if (beside > 0L) 1L, at, rep(col_at(cols$gap), length(down)))
  )
  gaps <- gaps[!is.na(gaps$row), ]

  list(
    values = values,
    rows = rows$keep, row_at = row_at(rows),
    cols = cols$keep, col_at = at,
    each = keep,
    gaps = gaps[order(gaps$col, gaps$row), ],
    top = top, left = left, bottom = bottom, right = right,
    hidden_rows = rows$hidden, hidden_cols = cols$hidden,
    hidden_each = vapply(each, `[[`, integer(1), "hidden")
  )
}

#' Write the values of a block
#'
#' @param units A list with the values of each formatting unit. The values of one unit are
#'   written alike: all of them in fixed notation, or all in scientific.
#' @param ... Arguments for [paint_format()].
#'
#' @return A data frame with a row for each value, in order: the columns of
#'   [paint_format()] and the number of the `unit`.
#'
#' @keywords internal
#' @noRd
format_units <- function(units, ...) {
  if (length(units) == 0L) {
    return(NULL)
  }
  written <- lapply(units, paint_format, ...)
  out <- do.call(rbind, written)
  out$unit <- rep(seq_along(written), vapply(written, nrow, integer(1)))
  out
}

#' The cells of one block: the values and what is drawn with them
#'
#' How each of them looks is decided here, for every structure.
#'
#' @param at From [place_grid()].
#' @param text The written values, from [format_units()].
#' @param fill The colour behind each value.
#' @param row_label,col_label Text for the margins, or `NULL`.
#' @param row_named,col_named Is that text a name? If not, it is an index.
#' @param cell_label Text to draw inside each cell under the value, or `NULL`.
#' @param ellipsis The `"..."` to draw.
#' @param col_label_row Which row the labels above the columns go in.
#'
#' @return A list of rows for the cell table, named by kind.
#'
#' @keywords internal
#' @noRd
block_cells <- function(at, text, fill, row_label, col_label, row_named, col_named,
                        cell_label, ellipsis, col_label_row = 1L) {
  v <- at$values
  list(
    value = cell_rows(
      "value",
      row = v$row, col = v$col, i = v$i, j = v$j, fmt_group = text$unit,
      sig = text$sig, insig = text$insig, head = text$head, tail = text$tail,
      ink = text$ink, fill = fill, border = "black", align = text$align
    ),
    cellindex = if (!is.null(cell_label)) {
      cell_rows(
        "cellindex",
        row = v$row, col = v$col, i = v$i, j = v$j, sig = cell_label,
        ink = "grey50", size_rel = 0.7, dy_rel = cellindex_dy
      )
    },
    rowlabel = if (!is.null(row_label)) {
      cell_rows(
        "rowlabel",
        row = at$row_at, col = 1L, i = at$rows, sig = row_label,
        ink = lane_ink(row_named), align = "right", size_rel = lane_size(row_named)
      )
    },
    collabel = if (!is.null(col_label)) {
      cell_rows(
        "collabel",
        row = col_label_row, col = at$col_at, j = at$cols, sig = col_label,
        ink = lane_ink(col_named), size_rel = lane_size(col_named)
      )
    },
    ellipsis = gap_cells(at$gaps$row, at$gaps$col, ellipsis)
  )
}

# The whole table ---------------------------------------------------------------

#' Build the cell table
#'
#' The arguments are those of the painters, and mean the same. An argument that does not
#' apply to the structure is ignored.
#'
#' Each structure describes itself as a grid, a list with these parts:
#'
#' \describe{
#'   \item{`depth`}{How many values there are in each column. Only a list has columns of
#'     different depths.}
#'   \item{`mask`}{A logical matrix with a row for each value of the deepest column: which
#'     cells to highlight.}
#'   \item{`units`}{A function of what [place_grid()] returns that gives the values to
#'     draw, column by column, as a list with an entry for each formatting unit.}
#'   \item{`subscript`}{A function of `i` and `j` that writes the expression for a cell. With
#'     one of them it writes the expression for a row or a column.}
#'   \item{`index`}{Which index labels to draw, from [index_lanes()].}
#'   \item{`row_names`, `col_names`}{The names to draw in the margins, or `NULL`.}
#'   \item{`cell_names`}{The names to use inside the cells, a list with `row` and `col`.}
#'   \item{`headings`, `types`}{Functions of `j` that write the headings and the types over
#'     the columns, or `NULL` to leave them out.}
#'   \item{`max_rows`, `max_cols`}{When to leave out the middle, unless the caller says.}
#'   \item{`nouns`}{What the note calls a row and a column.}
#'   \item{`gap`, `whole`}{Only for a list, whose columns do not share their rows: the space
#'     to leave between them, and which of them are a single cell that stands for all the
#'     values.}
#' }
#'
#' @param styled Draw the headings as a card: in bold, on a tinted band, inside the heavy
#'   border. The painters ask for it with every palette but `"classic"`.
#' @param max_dec_width Widest a number may be before its unit is written in scientific
#'   notation.
#' @param ellipsis The `"..."` to draw.
#'
#' @return The cell table. See [cell_rows()] for its columns. Its attributes are `n_row` and
#'   `n_col`, the size of the drawing in cells; `hidden_rows` and `hidden_cols`, how much is
#'   left out; `note`, which says so in words, or `NA`; and `sep_w`, only for a list with a
#'   `gap`, the width of the empty columns.
#'
#' @keywords internal
#' @noRd
paint_cells <- function(data,
                        highlight_area = NULL,
                        highlight_color = NULL,
                        show_indices = "none",
                        layout = c("vertical", "horizontal"),
                        summarise = FALSE,
                        show_names = TRUE,
                        show_types = TRUE,
                        show_dimnames = "all",
                        show_rownames = NULL,
                        name_align = c("center", "left", "right"),
                        type_align = c("center", "left", "right"),
                        sigfig = 3L,
                        subtle_digits = c("insignificant", "rounded", "none"),
                        max_chars = 12L,
                        max_name_chars = 8L,
                        max_dec_width = 13L,
                        max_rows = NULL,
                        max_cols = NULL,
                        max_slices = NULL,
                        slices_per_row = NULL,
                        show_all = FALSE,
                        gap = 0,
                        styled = FALSE,
                        ellipsis = "...") {
  layout <- match.arg(layout)
  subtle_digits <- match.arg(subtle_digits)
  name_align <- match.arg(name_align)
  type_align <- match.arg(type_align)
  if (is.null(highlight_color)) {
    # The name by which `apply_palette()` knows the highlight.
    highlight_color <- "lemonchiffon"
  }
  if (is_paint_array(data) && length(dim(data)) > 2L) {
    return(array_cells(
      data,
      highlight_area = highlight_area, highlight_color = highlight_color,
      show_indices = show_indices, show_dimnames = show_dimnames,
      sigfig = sigfig, subtle_digits = subtle_digits,
      max_chars = max_chars, max_name_chars = max_name_chars,
      max_dec_width = max_dec_width,
      max_rows = max_rows, max_cols = max_cols, max_slices = max_slices,
      slices_per_row = slices_per_row, show_all = show_all, ellipsis = ellipsis
    ))
  }
  grid <- if (is.data.frame(data)) {
    data_frame_grid(
      data, highlight_area, show_indices, show_names, show_types, show_rownames,
      max_chars = max_chars, ellipsis = ellipsis
    )
  } else if (is_paint_list(data)) {
    list_grid(
      data, highlight_area, show_indices, show_names, show_types, summarise, gap,
      max_chars = max_chars, ellipsis = ellipsis
    )
  } else if (is.matrix(data)) {
    matrix_grid(data, highlight_area, show_indices, show_dimnames)
  } else if (is_paint_vector(data)) {
    vector_grid(data, highlight_area, show_indices, show_names, layout)
  } else if (length(dim(data)) == 1L) {
    stop(
      "paintr does not draw an array with one dimension. Turn it into a vector first, ",
      "with `c(data)`.",
      call. = FALSE
    )
  } else {
    stop("paintr does not draw data of class `", class(data)[[1L]], "`.", call. = FALSE)
  }

  # The rows of labels above the values, from the top down, and the one column of labels
  # beside them.
  lanes <- c(
    collabel = grid$index$column || !is.null(grid$col_names),
    header = !is.null(grid$headings),
    type = !is.null(grid$types)
  )
  lane_row <- cumsum(lanes)
  has_row_labels <- grid$index$row || !is.null(grid$row_names)
  gap <- if (is.null(grid$gap)) 0 else grid$gap
  at <- place_grid(
    grid$depth,
    max_rows = if (is.null(max_rows)) grid$max_rows else max_rows,
    max_cols = if (is.null(max_cols)) grid$max_cols else max_cols,
    show_all = show_all,
    above = sum(lanes), beside = as.integer(has_row_labels),
    step = if (gap > 0) 2L else 1L
  )

  marked <- grid$mask[cbind(at$values$i, at$values$j)]
  if (!is.null(grid$whole)) {
    # A cell that stands for a whole element is not about one of its values.
    at$values$i[grid$whole[at$values$j]] <- NA_integer_
  }
  block <- block_cells(
    at,
    text = format_units(
      grid$units(at),
      sigfig = sigfig, max_chars = max_chars, max_dec_width = max_dec_width,
      subtle_digits = subtle_digits, ellipsis = ellipsis
    ),
    fill = ifelse(marked, highlight_color, "white"),
    row_label = if (has_row_labels) {
      lane_text(
        grid$row_names, at$rows, function(x) grid$subscript(i = x),
        max_chars = max_chars, ellipsis = ellipsis
      )
    },
    # One long column name makes every column of a matrix wider, so these are cut shorter
    # than the names in the margin, which take no space from the values.
    col_label = if (lanes[["collabel"]]) {
      lane_text(
        grid$col_names, at$cols, function(x) grid$subscript(j = x),
        max_chars = max_name_chars, ellipsis = ellipsis, arg = "max_name_chars"
      )
    },
    row_named = !is.null(grid$row_names),
    col_named = !is.null(grid$col_names),
    cell_label = if (grid$index$cell) {
      grid$subscript(
        i = axis_sub(grid$cell_names$row, at$values$i, max_name_chars),
        j = axis_sub(grid$cell_names$col, at$values$j, max_name_chars)
      )
    },
    ellipsis = ellipsis
  )
  header <- if (lanes[["header"]]) {
    cell_rows(
      "header",
      row = lane_row[["header"]], col = at$col_at, j = at$cols,
      sig = grid$headings(at$cols), align = name_align,
      fontface = if (styled) "bold" else "plain", size_rel = 0.9
    )
  }
  type <- if (lanes[["type"]]) {
    cell_rows(
      "type",
      row = lane_row[["type"]], col = at$col_at, j = at$cols,
      sig = grid$types(at$cols), ink = "grey50", align = type_align, size_rel = 0.8
    )
  }

  # The heavy border goes around a rectangle. The columns of a list can end at different
  # depths, or stand apart, and then there is none to draw it around. A list whose
  # elements share a length gets one, as the data frame it could be does.
  borders <- if (all(grid$depth == grid$depth[[1L]]) && gap == 0) {
    border_cells(at, if (styled && lanes[["header"]]) lane_row[["header"]])
  }

  out <- rbind(
    borders, block$collabel, header, type,
    block$rowlabel, block$value, block$cellindex, block$ellipsis
  )
  rownames(out) <- NULL
  attr(out, "n_row") <- at$bottom
  attr(out, "n_col") <- at$right
  if (gap > 0 && at$right > 1L) {
    attr(out, "sep_w") <- rep_len(c(NA_real_, gap), at$right)
  }
  # Elements of a list hide different numbers of values, so there the values are counted.
  attr(out, "hidden_rows") <- if (is.null(grid$gap)) at$hidden_rows else sum(at$hidden_each)
  attr(out, "hidden_cols") <- at$hidden_cols
  attr(out, "note") <- elide_note(
    attr(out, "hidden_rows"), at$hidden_cols,
    is_vec = identical(grid$nouns, "element"), nouns = grid$nouns
  )
  out
}

#' Stop when there is nothing to draw, or far too much
#'
#' The limit holds under `show_all = TRUE` as well.
#'
#' @param n How many values the data holds.
#' @param what The start of the sentence that says so.
#'
#' @keywords internal
#' @noRd
check_size <- function(n, what) {
  if (n == 0) {
    stop("Cannot paint an empty data structure.", call. = FALSE)
  }
  if (n > 1e5) {
    stop(what, ", which is more than the 100000 cells paintr will draw.", call. = FALSE)
  }
}

#' Check `highlight_area` and give it the shape of the data
#'
#' `NULL` marks nothing, a single value applies to every cell, and `NA` counts as `FALSE`.
#'
#' @param highlight_area What the caller passed.
#' @param dims The dimensions it has to have.
#' @param is_vec Is the data a vector? Then only the number of values has to match.
#'
#' @return A logical matrix or array with dimensions `dims`.
#'
#' @keywords internal
#' @noRd
resolve_highlight <- function(highlight_area, dims, is_vec = FALSE) {
  shape <- if (length(dims) > 2L) "array" else "matrix"
  if (is.null(highlight_area)) {
    highlight_area <- FALSE
  }
  if (!is.logical(highlight_area)) {
    stop(
      "`highlight_area` must be a logical vector or ", shape, ", not: ",
      class(highlight_area)[1L],
      call. = FALSE
    )
  }
  n <- length(highlight_area)
  given <- dim(highlight_area)
  if (n != 1L && is_vec && n != prod(dims)) {
    stop(
      "`highlight_area` must have ", prod(dims), " values to match the data, but it has ",
      n, ".",
      call. = FALSE
    )
  }
  if (n != 1L && !is_vec && !identical(as.integer(given), as.integer(dims))) {
    stop(
      "`highlight_area` must be a ", paste(dims, collapse = " by "), " logical ", shape,
      " to match the data, but it is ",
      if (is.null(given)) paste0("a length-", n, " vector") else paste(given, collapse = " by "),
      ".",
      call. = FALSE
    )
  }
  highlight_area[is.na(highlight_area)] <- FALSE
  array(as.logical(highlight_area), dim = dims)
}

#' Drop the class that `I()` adds
#'
#' `data.frame(x = I(list(1:3)))` is the usual way to make a column that is a list. The
#' class would send it to the default formatting method instead of the one for a list.
#'
#' @keywords internal
#' @noRd
strip_asis <- function(x) {
  if (inherits(x, "AsIs")) {
    oldClass(x) <- setdiff(oldClass(x), "AsIs")
  }
  x
}
