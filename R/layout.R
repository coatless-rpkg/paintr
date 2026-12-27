# Fitting a cell table to a drawing area.
#
# `paint_resolve()` works out where every cell goes and how large the text can be. It never
# asks a device: the size of the area and the widths of strings are handed to it (see
# R/measure.R). So the same arithmetic serves base graphics, grid, `paint_size()`, which
# has no device, and the tests.
#
# Positions are in inches from the bottom left corner of the area. Font sizes are in
# points.

#' Options for the layout
#'
#' @param family Font family, or `NULL` for the one that the device uses by default.
#' @param fontsize Font size in points, or `NULL` to fit the text to the area.
#' @param min_pt Smallest size that is easy to read. Text that has to be smaller is drawn
#'   smaller, with a warning. Drawn at `min_pt`, it would overlap.
#' @param max_pt Largest size to choose. Without it, a matrix of one cell would be drawn in
#'   letters as tall as the device.
#' @param pad How much of a cell to leave empty, from 0 to 1. `pdf()` rounds font sizes to
#'   whole points, and this is the room for text that comes out larger than asked for.
#' @param ref_pt The size at which strings are measured, before their width is scaled to
#'   the size at which they are drawn. It is large to make the same rounding harmless.
#' @param grey Colour of the digits after `sigfig` in the classic look. A palette has its
#'   own.
#' @param palette See [resolve_palette()].
#'
#' @return A list of the options, and `corner`, the radius of rounded corners in points. The
#'   classic look has square ones.
#'
#' @keywords internal
#' @noRd
paint_opts <- function(family = "mono",
                       fontsize = NULL,
                       min_pt = 5,
                       max_pt = 24,
                       pad = 0.12,
                       ref_pt = 100,
                       grey = "grey70",
                       palette = NULL) {
  if (!is.null(fontsize)) {
    if (!is_number(fontsize) || fontsize <= 0) {
      stop("`fontsize` must be a single positive number, or NULL to autofit.", call. = FALSE)
    }
    fontsize <- as.double(fontsize)
  }
  if (!is_number(min_pt) || min_pt <= 0) {
    stop("`min_pt` must be a single positive number.", call. = FALSE)
  }
  if (!is_number(max_pt) || max_pt < min_pt) {
    stop("`max_pt` must be a single number of at least `min_pt`.", call. = FALSE)
  }
  if (!is_number(pad) || pad < 0 || pad >= 1) {
    stop("`pad` must be a single number between 0 and 1.", call. = FALSE)
  }
  if (!is_number(ref_pt) || ref_pt <= 0) {
    stop("`ref_pt` must be a single positive number.", call. = FALSE)
  }
  palette <- resolve_palette(palette)
  if (!is.null(palette)) {
    grey <- palette$insig
  }
  list(
    family = if (length(family) == 0L) "" else as.character(family)[[1L]],
    fontsize = fontsize,
    min_pt = as.double(min_pt),
    max_pt = as.double(max_pt),
    pad = as.double(pad),
    ref_pt = as.double(ref_pt),
    grey = as.character(grey)[[1L]],
    palette = palette,
    corner = if (is.null(palette)) 0 else 3
  )
}

#' How large the cells can be, and where the drawing starts
#'
#' The cells keep their shape: a column of width 1 is as wide as a row is high. So the
#' drawing fills the area in one direction, and is centred in the other.
#'
#' @param col_w Column widths in row heights, from [column_widths()].
#' @param n_row Number of drawn rows.
#' @param panel The drawing area, a list with `w_in` and `h_in`.
#'
#' @return A list: `u`, the height of a row in inches; `x0` and `y0`, the bottom left
#'   corner of the drawing; `w_units` and `h_units`, its size in row heights.
#'
#' @keywords internal
#' @noRd
cell_geometry <- function(col_w, n_row, panel) {
  w_units <- sum(col_w)
  h_units <- as.double(n_row)
  if (!is.finite(w_units) || w_units <= 0 || !is.finite(h_units) || h_units <= 0) {
    stop("The cell table has no extent to lay out.")
  }
  u <- min(panel$w_in / w_units, panel$h_in / h_units)
  list(
    u = u,
    x0 = (panel$w_in - u * w_units) / 2,
    y0 = (panel$h_in - u * h_units) / 2,
    w_units = w_units,
    h_units = h_units
  )
}

#' How wide the text of each cell is, in inches per point
#'
#' Width is proportional to font size, so it is enough to measure once.
#'
#' Numbers that are lined up on the decimal point take up more room than the widest of
#' them: the widest part before the point and the widest part after it. `1000` and `0.001`
#' take up eight characters.
#'
#' @param cells A cell table.
#' @param measure How to measure text, from [measure_base()].
#' @param ref_pt The font size to measure at.
#'
#' @return A number for each cell.
#'
#' @keywords internal
#' @noRd
cell_demand <- function(cells, measure, ref_pt) {
  width <- function(s) measure$w(s, ref_pt) / ref_pt
  out <- (measure$w(cells$sig, ref_pt) + measure$w(cells$insig, ref_pt)) / ref_pt

  lined_up <- cells$align == "decimal" & !is.na(cells$fmt_group)
  if (any(lined_up)) {
    before <- width(cells$head)
    after <- width(cells$tail)
    for (unit in unique(cells$fmt_group[lined_up])) {
      here <- which(lined_up & cells$fmt_group == unit)
      out[here] <- pmax(out[here], max(before[here]) + max(after[here]))
    }
  }
  out
}

#' Largest font size at which all the text fits
#'
#' Text has to fit the width of its columns and the height of its row, and stay clear of
#' other text in the same cell. Each of these allows a size, and the smallest is taken. It
#' can be smaller than `min_pt`: see [paint_opts()].
#'
#' @param cells A cell table.
#' @param col_w Column widths in row heights.
#' @param u Height of a row in inches.
#' @param measure How to measure text, from [measure_base()].
#' @param opts From [paint_opts()].
#'
#' @return A font size in points, `opts$max_pt` at most.
#'
#' @keywords internal
#' @noRd
fit_fontsize <- function(cells, col_w, u, measure, opts) {
  line <- measure$h(height_ref, opts$ref_pt)[[1L]] / opts$ref_pt

  fitted <- which(cells$fit & (nzchar(cells$sig) | nzchar(cells$insig)))
  if (length(fitted) == 0L) {
    return(min(if (line > 0) u * (1 - opts$pad) / line else Inf, opts$max_pt))
  }

  room <- u * span_widths(cells, col_w) * (1 - opts$pad)
  wide <- cell_demand(cells, measure, opts$ref_pt) * cells$size_rel
  by_width <- ifelse(wide > 0, room / wide, Inf)

  # Text that is drawn off centre is closer to the edge of the cell, and has to leave the
  # same distance on the other side.
  room <- u * pmax((1 - opts$pad) - 2 * abs(cells$dy_rel), 0)
  by_height <- if (line > 0) room / (line * cells$size_rel) else rep(Inf, nrow(cells))

  min(
    pmin(by_width, by_height)[fitted],
    stacked_fontsize(cells, fitted, u, line, opts),
    opts$max_pt
  )
}

#' Largest font size at which text in the same cell does not touch
#'
#' The index inside a cell is drawn under the value, `dy_rel` row heights lower. The two do
#' not touch as long as
#'
#'     (height of the value + height of the index) / 2 <= distance between their centres
#'
#' and since height is proportional to font size, that gives the size directly.
#'
#' The height that counts is that of the ink. A device reports the height of a capital
#' letter, about 0.56 times the font size, and the brackets of `[1, 1]` take up 0.82 times.
#' No character of plain text takes up more than the font size itself, so that is used
#' when it is larger than what the device says.
#'
#' Nothing here asks what a cell is. It keeps any two texts apart that share a place.
#'
#' @param cells A cell table.
#' @param fitted Which rows of it have text that must fit.
#' @param u Height of a row in inches.
#' @param line Height of a line in inches per point, as the device reports it.
#' @param opts From [paint_opts()].
#'
#' @return A font size in points, or `Inf` when no cell holds two texts.
#'
#' @keywords internal
#' @noRd
stacked_fontsize <- function(cells, fitted, u, line, opts) {
  if (line <= 0 || length(fitted) < 2L) {
    return(Inf)
  }
  # In order of place, and from the top down within a place, only neighbours can touch.
  k <- fitted[order(cells$row[fitted], cells$col[fitted], -cells$dy_rel[fitted])]
  upper <- k[-length(k)]
  lower <- k[-1L]
  apart <- cells$dy_rel[upper] - cells$dy_rel[lower]
  stacked <- which(
    cells$row[upper] == cells$row[lower] & cells$col[upper] == cells$col[lower] & apart > 0
  )
  if (length(stacked) == 0L) {
    return(Inf)
  }
  ink <- max(line, 1 / 72)
  size <- cells$size_rel[upper][stacked] + cells$size_rel[lower][stacked]
  min(2 * apart[stacked] * u * (1 - opts$pad) / (ink * size))
}

#' Where the text of each cell starts
#'
#' All text is drawn from its left end. The digits in full ink and the grey ones after them
#' are two strings, because neither base graphics nor grid draws one string in two colours,
#' and the second has to start where the first one ends.
#'
#' Numbers of one unit have their decimal points in line. The widest part before the point
#' decides where that is, so it works in any font. Padding with spaces would only work in
#' a monospaced one.
#'
#' @param cells A cell table.
#' @param col_w Column widths in row heights.
#' @param u Height of a row in inches.
#' @param fontsize Font size of a value, in points.
#' @param measure How to measure text, from [measure_base()].
#' @param opts From [paint_opts()].
#'
#' @return A list with `dx_sig` and `dx_insig`: how far from the centre of the cell each
#'   part starts, in inches.
#'
#' @keywords internal
#' @noRd
span_dx <- function(cells, col_w, u, fontsize, measure, opts) {
  pt <- fontsize * cells$size_rel
  width <- function(s) measure_sizes(measure$w, s, pt)
  sig <- width(cells$sig)
  whole <- sig + width(cells$insig)

  # Half of the room in the columns that the cell spans, because the centre is theirs too.
  half <- u * span_widths(cells, col_w) * (1 - opts$pad) / 2
  start <- -whole / 2
  left <- which(cells$align == "left")
  start[left] <- -half[left]
  right <- which(cells$align == "right")
  start[right] <- half[right] - whole[right]

  lined_up <- cells$align == "decimal" & !is.na(cells$fmt_group)
  if (any(lined_up)) {
    before <- width(cells$head)
    after <- width(cells$tail)
    for (unit in unique(cells$fmt_group[lined_up])) {
      here <- which(lined_up & cells$fmt_group == unit)
      widest <- max(before[here])
      start[here] <- -(widest + max(after[here])) / 2 + (widest - before[here])
    }
  }
  list(dx_sig = start, dx_insig = start + sig)
}

#' Fit a cell table to a drawing area
#'
#' Everything that the two renderers have in common is decided here: the colours, the font
#' size, and where every rectangle and string goes.
#'
#' @param cells A cell table, from [paint_cells()].
#' @param col_w Column widths in row heights, from [column_widths()].
#' @param n_row Number of drawn rows.
#' @param panel The drawing area, a list with `w_in` and `h_in`.
#' @param measure How to measure text, from [measure_base()].
#' @param opts From [paint_opts()].
#'
#' @return A list:
#'   \describe{
#'     \item{`cells`}{The cell table with the colours of the palette and more columns.
#'       `xl`, `xr`, `yb` and `yt` are the edges of the cell. `x` and `y` are the centre of
#'       its text, and `dx_sig` and `dx_insig` how far from there the two parts of it
#'       start. `fontsize` is its size in points.}
#'     \item{`fontsize`}{The font size of a value, in points.}
#'     \item{`floored`}{Is that smaller than `opts$min_pt`?}
#'     \item{`u`}{Height of a row, in inches.}
#'     \item{`x0`, `y0`}{The bottom left corner of the drawing.}
#'   }
#'
#' @keywords internal
#' @noRd
paint_resolve <- function(cells, col_w, n_row, panel, measure, opts = paint_opts()) {
  if (!is.data.frame(cells)) {
    stop("`cells` must be a cell table data frame.")
  }
  if (length(col_w) < max(cells$col)) {
    stop(
      "`col_w` has ", length(col_w), " widths but the cell table draws ",
      max(cells$col), " columns."
    )
  }
  cells <- apply_palette(cells, opts$palette)
  # The border of a block has round corners, like the band behind the headings. In the
  # classic look `corner` is 0 and they are square.
  rounded <- cells$radius > 0 | (!is.na(cells$border) & cells$lwd >= outline_lwd)
  cells$radius <- ifelse(rounded, opts$corner / 72, 0)

  geom <- cell_geometry(col_w, n_row, panel)
  u <- geom$u
  fontsize <- if (is.null(opts$fontsize)) {
    fit_fontsize(cells, col_w, u, measure, opts)
  } else {
    opts$fontsize
  }
  start <- span_dx(cells, col_w, u, fontsize, measure, opts)
  cells$fontsize <- fontsize * cells$size_rel
  cells$dx_sig <- start$dx_sig
  cells$dx_insig <- start$dx_insig

  # From the left edge of the first column to the right edge of the last, and the same
  # from top to bottom. Row 1 is at the top.
  edge <- c(0, cumsum(col_w))
  cells$xl <- geom$x0 + u * edge[cells$col]
  cells$xr <- geom$x0 + u * edge[cells$col_end + 1L]
  cells$yt <- geom$y0 + u * (n_row - cells$row + 1L)
  cells$yb <- geom$y0 + u * (n_row - cells$row_end)
  cells$x <- (cells$xl + cells$xr) / 2
  cells$y <- (cells$yb + cells$yt) / 2 + u * cells$dy_rel

  list(
    cells = cells,
    fontsize = fontsize,
    floored = isTRUE(fontsize < opts$min_pt),
    u = u,
    x0 = geom$x0,
    y0 = geom$y0
  )
}
