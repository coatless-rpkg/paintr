# Drawing with grid, for ggplot2.
#
# ggplot2 does not know how large a plot is until it draws it, so the text cannot be
# fitted when the plot is built. It is fitted by a grob: grid calls `makeContent()` when it
# draws one, and the size is known by then. `gpaint_skin()` puts the grob into a plot.
#
# This file uses grid alone. ggplot2 is only suggested, and is not needed here.

#' A grob that fits its text when it is drawn
#'
#' @param cells A cell table, from [paint_cells()].
#' @param col_w Column widths in row heights, from [column_widths()].
#' @param n_row Number of drawn rows.
#' @param opts From [paint_opts()].
#' @param warn_floor Warn when the text comes out smaller than `opts$min_pt`?
#' @param name,vp Passed to [grid::gTree()].
#'
#' @return A gTree of class `"paintr_grob"`.
#'
#' @keywords internal
#' @noRd
paintr_grob <- function(cells, col_w, n_row, opts = paint_opts(),
                        warn_floor = TRUE, name = NULL, vp = NULL) {
  if (!is.data.frame(cells) || nrow(cells) == 0L) {
    stop("`cells` must be a non-empty cell table data frame.")
  }
  if (!is.numeric(col_w) || length(col_w) < max(cells$col)) {
    stop(
      "`col_w` has ", length(col_w), " widths but the cell table draws ",
      max(cells$col), " columns."
    )
  }
  if (!is_number(n_row) || n_row < 1) {
    stop("`n_row` must be a single positive number.")
  }

  # An environment, because grid draws a copy of the grob. A change to a list would be
  # gone by the next time it is drawn.
  state <- new.env(parent = emptyenv())
  state$warned <- FALSE
  grid::gTree(
    cells = cells,
    col_w = as.double(col_w),
    n_row = as.integer(n_row),
    opts = opts,
    warn_floor = isTRUE(warn_floor),
    state = state,
    name = name,
    vp = vp,
    cl = "paintr_grob"
  )
}

#' Fit the text and draw it
#'
#' @param x A `paintr_grob`.
#'
#' @return `x`, with everything to draw as its children.
#'
#' @keywords internal
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.paintr_grob <- function(x) {
  resolved <- paint_resolve(
    x$cells, x$col_w, x$n_row,
    panel = panel_grid(),
    measure = measure_grid(x$opts$family),
    opts = x$opts
  )
  if (resolved$floored) {
    warn_floor_once(x$state, x$warn_floor, resolved, x$opts, grDevices::dev.size("in"))
  }
  grid::setChildren(x, paintr_children(resolved, x$opts))
}

#' Warn about small text, the first time only
#'
#' A plot is drawn again whenever its window changes size or it is saved.
#'
#' @param state The environment that the grob keeps.
#' @param enabled Was the warning wanted when the plot was made? The option is read again
#'   here, because it can be set between making the plot and drawing it.
#' @param resolved,opts,dev_in See [floor_message()].
#'
#' @return `TRUE` if there was a warning, invisibly.
#'
#' @keywords internal
#' @noRd
warn_floor_once <- function(state, enabled, resolved, opts, dev_in) {
  if (state$warned || !enabled || !isTRUE(getOption("paintr.warn_floor", TRUE))) {
    return(invisible(FALSE))
  }
  state$warned <- TRUE
  warning(floor_message(resolved, opts, dev_in), call. = FALSE)
  invisible(TRUE)
}

#' The grobs that make up the drawing
#'
#' @param resolved From [paint_resolve()].
#' @param opts From [paint_opts()].
#'
#' @return A [grid::gList()]: one grob for all the square cells, one for each rounded one,
#'   and one for each of the two parts of the text.
#'
#' @keywords internal
#' @noRd
paintr_children <- function(resolved, opts) {
  inches <- function(x) grid::unit(x, "in")
  boxed <- boxed_cells(resolved$cells)
  square <- boxed[boxed$radius <= 0, , drop = FALSE]
  round <- boxed[boxed$radius > 0, , drop = FALSE]

  squares <- if (nrow(square) > 0L) {
    list(grid::rectGrob(
      x = inches(square$xl), y = inches(square$yb),
      width = inches(square$xr - square$xl), height = inches(square$yt - square$yb),
      just = c("left", "bottom"),
      gp = grid::gpar(fill = square$fill, col = square$border, lwd = square$lwd),
      name = "paintr.rect"
    ))
  }
  rounds <- lapply(seq_len(nrow(round)), function(k) {
    cell <- round[k, ]
    shape <- rounded_rect_xy(cell$xl, cell$yb, cell$xr, cell$yt, cell$radius)
    grid::polygonGrob(
      x = inches(shape$x), y = inches(shape$y),
      gp = grid::gpar(fill = cell$fill, col = cell$border, lwd = max(cell$lwd, 1)),
      name = paste0("paintr.round.", k)
    )
  })
  span <- function(which, colour) {
    inked <- inked_cells(resolved$cells, which)
    if (nrow(inked) == 0L) {
      return(NULL)
    }
    list(grid::textGrob(
      label = inked[[which]],
      x = inches(inked$x) + inches(inked[[paste0("dx_", which)]]), y = inches(inked$y),
      hjust = 0, vjust = 0.5,
      gp = grid::gpar(
        col = if (is.null(colour)) inked$ink else colour,
        fontsize = inked$fontsize, fontfamily = opts$family, fontface = inked$fontface
      ),
      name = paste0("paintr.", which)
    ))
  }
  do.call(grid::gList, c(squares, rounds, span("sig", NULL), span("insig", opts$grey)))
}
