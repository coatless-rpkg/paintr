# What both renderers ask about a cell table.
#
# `render_base()` and `paintr_grob()` draw the same table. Anything they would both have to
# work out is worked out here, so that they cannot come to different answers.

#' The cells that are drawn as a rectangle, in drawing order
#'
#' Those with a fill or a border. A heavier border is drawn later, which puts the outline
#' of a block on top of the borders of its cells.
#'
#' @param cells A cell table.
#'
#' @return The rows of `cells` to draw, in order.
#'
#' @keywords internal
#' @noRd
boxed_cells <- function(cells) {
  boxed <- cells[!is.na(cells$fill) | !is.na(cells$border), , drop = FALSE]
  boxed[order(boxed$lwd), , drop = FALSE]
}

#' The cells that have text to draw
#'
#' A missing string counts as no text. `nzchar(NA)` is `TRUE`, so it is asked separately.
#'
#' @param cells A cell table.
#' @param span Which part of the text: `"sig"`, the digits in full ink, `"insig"`, the grey
#'   ones, or both for the cells that have either.
#'
#' @return The rows of `cells` to draw.
#'
#' @keywords internal
#' @noRd
inked_cells <- function(cells, span = c("sig", "insig")) {
  span <- match.arg(span, several.ok = TRUE)
  drawn <- function(s) !is.na(cells[[s]]) & nzchar(cells[[s]])
  cells[Reduce(`|`, lapply(span, drawn)), , drop = FALSE]
}

#' A rectangle with rounded corners, as a polygon
#'
#' Base graphics cannot draw one, so both renderers draw these points.
#'
#' @param xl,yb,xr,yt Left, bottom, right and top.
#' @param r Radius of the corners, no more than half of the shorter side. `0` gives a
#'   plain rectangle.
#' @param n Number of points on each corner.
#'
#' @return A list with the `x` and `y` of the corners, anticlockwise from the bottom left.
#'
#' @keywords internal
#' @noRd
rounded_rect_xy <- function(xl, yb, xr, yt, r, n = 8L) {
  r <- min(r, (xr - xl) / 2, (yt - yb) / 2)
  if (r <= 0) {
    return(list(x = c(xl, xr, xr, xl), y = c(yb, yb, yt, yt)))
  }
  # Each corner is a quarter turn around its own centre.
  from <- c(pi, 3 * pi / 2, 0, pi / 2)
  to <- c(3 * pi / 2, 2 * pi, pi / 2, pi)
  angle <- unlist(Map(seq, from, to, length.out = n))
  centre_x <- rep(c(xl, xr, xr, xl) + r * c(1, -1, -1, 1), each = n)
  centre_y <- rep(c(yb, yb, yt, yt) + r * c(1, 1, -1, -1), each = n)
  list(x = centre_x + r * cos(angle), y = centre_y + r * sin(angle))
}

#' The warning for text that is hard to read
#'
#' Text that does not fit at `opts$min_pt` is drawn smaller, and this says so. It names a
#' size of device that is large enough. The size is a little generous: the margins do not
#' grow with the device, so the drawing gains more than the device does.
#'
#' @param resolved From [paint_resolve()].
#' @param opts From [paint_opts()].
#' @param dev_in Width and height of the device in inches, or `NULL` to name no size.
#'
#' @return A string, in plain ASCII because it can end up in the log of any machine.
#'
#' @keywords internal
#' @noRd
floor_message <- function(resolved, opts, dev_in = NULL) {
  pt <- function(x) paste(formatC(x, format = "f", digits = 1), "pt")
  need <- as.double(dev_in) * opts$min_pt / resolved$fontsize
  advice <- if (length(need) == 2L && all(is.finite(need))) {
    # Rounded up, because a size that is slightly too small does not help.
    need <- ceiling(need * 10) / 10
    paste0(
      "  * Enlarge the device to at least ", need[[1L]], " x ", need[[2L]], " inches:\n",
      "      png(width = ", need[[1L]], ", height = ", need[[2L]],
      ", units = \"in\", res = 96)\n",
      "      or set fig.width/fig.height in your knitr chunk.\n"
    )
  } else {
    "  * Enlarge the graphics device, or set fig.width/fig.height in your knitr chunk.\n"
  }
  paste0(
    "paintr is drawing ", sum(resolved$cells$kind == "value"), " cells at ",
    pt(resolved$fontsize), ", below the ", pt(opts$min_pt), " legibility floor.\n",
    advice,
    "  * Or draw fewer cells: lower `max_rows`/`max_cols`, or drop ",
    "`show_all = TRUE` to elide the middle.\n",
    "  Silence with options(paintr.warn_floor = FALSE)."
  )
}
