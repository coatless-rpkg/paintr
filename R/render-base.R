# Drawing with base graphics.
#
# Two things here are less simple than they look.
#
# `par()`. `render_base()` is the only function that changes it, and it puts back what it
# changed, and nothing else: see `restore_par()`.
#
# Drawing twice. A base plot is often recorded on one device and drawn again on another of
# a different size. knitr, pkgdown, `dev.copy()` and the plot pane of RStudio all do that.
# The cells follow the size of the new device, but text has a size in points and would stay
# as large as it was. So the text is fitted inside `grDevices::recordGraphics()`. That
# records the expression rather than what it drew, and fits the text again each time.
#
# The page is opened outside of it. Inside, `plot.new()` does not start a new recording:
# every plot would be recorded together with all those before it, and knitr and pkgdown
# would take each one for an unfinished version of the next and drop it.

# The colour of the note under the drawing, and how far below the drawing it goes, in
# margin lines. `base_mai()` makes the room that `draw_bands()` uses.
note_ink <- "grey40"
note_line <- 0.4

# The caller's settings ---------------------------------------------------------

#' Note the caller's `par()`, and set the text size to 1
#'
#' `par()` gives the margins in lines, as `mar`, and in inches, as `mai`, but not which of the
#' two the caller set. The same goes for the plot region, when the caller has set it by hand:
#' `plt` gives its sides as shares of the panel, and `pin` its size in inches. It matters,
#' because R keeps the one that was set and works out the other whenever the layout changes.
#'
#' So this changes the layout, and sees what R keeps.
#'
#' One thing it does not show: on a page without outer margins, a region set with `pin` looks
#' like one set with `plt`. It is put back as `plt`. That is only different when the panels of
#' the page have different sizes.
#'
#' @return A list: `par`, everything that `par()` gives; `margins`, the names of the settings
#'   that bring the margins and the plot region back; and `line`, the height of a line of text
#'   in inches at `cex = 1`.
#'
#' @keywords internal
#' @noRd
note_par <- function() {
  op <- graphics::par()
  graphics::par(cex = 1)
  # Setting `mex` makes R work out the layout anew, which setting `cex` does not. No caller
  # has a line of exactly this height.
  graphics::par(mex = pi * op$mex)
  now <- graphics::par()
  graphics::par(mex = 1)
  kept <- function(what) isTRUE(all.equal(now[[what]], op[[what]]))

  margins <- if (kept("mar")) "mar" else "mai"
  region <- if (!follows_margins(now)) {
    # `par()` refuses a `plt` below zero, which is what a `pin` larger than the panel gives.
    if (kept("plt") && all(op$plt >= 0)) "plt" else "pin"
  }
  list(par = op, margins = c(margins, region), line = graphics::par("csi"))
}

#' Does the plot region follow from the margins?
#'
#' It does, unless `par(plt = )` or `par(pin = )` has set another.
#'
#' @param now The value of `par()`, after R has worked out the layout.
#'
#' @return `TRUE` or `FALSE`.
#'
#' @keywords internal
#' @noRd
follows_margins <- function(now) {
  # What the margins leave, in inches. `pty = "s"` takes the largest square in the middle.
  x <- c(now$mai[[2L]], now$fin[[1L]] - now$mai[[4L]])
  y <- c(now$mai[[1L]], now$fin[[2L]] - now$mai[[3L]])
  if (now$pty == "s") {
    side <- min(diff(x), diff(y))
    x <- mean(x) + c(-0.5, 0.5) * side
    y <- mean(y) + c(-0.5, 0.5) * side
  }
  isTRUE(all.equal(now$plt, c(x / now$fin[[1L]], y / now$fin[[2L]])))
}

#' Put the caller's `par()` back
#'
#' The usual `op <- par(no.readonly = TRUE)`, followed by `par(op)`, puts back too much. It
#' sets `mfrow`, `mfg`, `fig` and `new`, which say where the next plot goes. The page would
#' forget that a picture was drawn, so the next plot would land on top of it, and a page made
#' with `layout()` would lose its panels. So this puts back what `render_base()` changed and
#' nothing else: the text size, the margins and the coordinates.
#'
#' A line of text has the height that belongs to the `cex` at the time when R last worked out
#' the layout. That can be an earlier `cex` than the caller's current one, so there are two to
#' put back, one before the margins and one after.
#'
#' @param caller What [note_par()] returned.
#'
#' @keywords internal
#' @noRd
restore_par <- function(caller) {
  op <- caller$par
  graphics::par(cex = op$csi / caller$line)
  graphics::par(mex = op$mex)
  graphics::par(op[caller$margins])
  graphics::par(cex = op$cex)
  # The limits are logarithms when the axis is one, so the axis comes first.
  graphics::par(op[c("xlog", "ylog")])
  graphics::par(op[c("usr", "xaxp", "yaxp")])
  invisible(NULL)
}

#' Take the next panel, or a new page
#'
#' A device that is too small is refused before a page is opened, so that no empty page is
#' left behind. That is only possible when there is one panel. `layout()` can make panels of
#' different sizes, and `par("fin")` is the size of the last one that was used, not of the
#' next. There R finds out itself, in `plot.new()`.
#'
#' @param mai The margins to reserve, in inches.
#'
#' @keywords internal
#' @noRd
open_panel <- function(mai) {
  refuse <- function(why) {
    stop(
      "The graphics device is too small to draw on: ", why, ". Enlarge the device.",
      call. = FALSE
    )
  }
  fin <- graphics::par("fin")
  small <- fin[[1L]] <= mai[[2L]] + mai[[4L]] || fin[[2L]] <= mai[[1L]] + mai[[3L]]
  if (small && all(graphics::par("mfrow") == 1L)) {
    refuse("it leaves no room for the figure once the margins are reserved")
  }
  graphics::par(mai = mai)
  tryCatch(graphics::plot.new(), error = function(e) refuse(conditionMessage(e)))
}

# The text around the drawing -----------------------------------------------------

#' Is there any text to draw?
#'
#' `NULL`, `NA` and `""` all mean that there is not.
#'
#' @keywords internal
#' @noRd
has_text <- function(x) {
  length(x) >= 1L && !is.na(x[[1L]]) && nzchar(as.character(x)[[1L]])
}

# Height of a line of text at `pt` points, in inches, with the space around it.
line_height <- function(pt) 1.4 * pt / 72

#' The margins that the title, the subtitle and the note need
#'
#' In inches. Margins in lines would depend on the font size of the device.
#'
#' @param graph_title,graph_subtitle,note The text, or `NULL` for none.
#' @param title_pt,subtitle_pt,note_pt Font sizes, in points.
#' @param side_in Margin to the left and right, in inches.
#' @param pad_in Space between the text and the drawing, in inches. A side without text
#'   gets this much too, or the edge of the device would cut a border in half.
#' @param csi Height of a margin line, in inches. The note is placed in lines.
#'
#' @return The margins as `par("mai")` has them: bottom, left, top and right.
#'
#' @keywords internal
#' @noRd
base_mai <- function(graph_title = NULL, graph_subtitle = NULL, note = NULL,
                     title_pt = 12, subtitle_pt = 9, note_pt = 8,
                     side_in = 0.1, pad_in = 0.06, csi = 0.2) {
  top <- sum(
    if (has_text(graph_title)) line_height(title_pt),
    if (has_text(graph_subtitle)) line_height(subtitle_pt)
  )
  bottom <- if (has_text(note)) note_line * csi + line_height(note_pt) else 0
  c(bottom + pad_in, side_in, top + pad_in, side_in)
}

#' How wide the text around the drawing is
#'
#' [paint_size()] needs to know, because a title can be wider than a narrow drawing.
#'
#' @inheritParams base_mai
#' @param measure How to measure text, from [measure_base()].
#'
#' @return The width of the widest line, in inches.
#'
#' @keywords internal
#' @noRd
base_chrome_w <- function(graph_title = NULL, graph_subtitle = NULL, note = NULL,
                          measure = measure_mono(),
                          title_pt = 12, subtitle_pt = 9, note_pt = 8) {
  width <- function(text, pt) {
    if (has_text(text)) measure$w(as.character(text)[[1L]], pt) else 0
  }
  max(
    width(graph_title, title_pt),
    width(graph_subtitle, subtitle_pt),
    width(note, note_pt)
  )
}

#' Make a line of text fit
#'
#' By drawing it smaller, but no smaller than `min_pt`. If that is not enough, the end is
#' cut off.
#'
#' @param text A string.
#' @param pt The size it is meant to have, in points. Text that fits keeps it.
#' @param avail The width there is for it, in the units of the plot.
#' @param ps The font size of the device, `par("ps")`.
#' @param family Font family.
#' @param min_pt Smallest size to use.
#' @param ellipsis What to put at the end of text that is cut off.
#'
#' @return A list of `text` and `pt`.
#'
#' @keywords internal
#' @noRd
fit_band <- function(text, pt, avail, ps, family,
                     min_pt = 5, ellipsis = getOption("paintr.ellipsis", "...")) {
  text <- as.character(text)[[1L]]
  width <- function(s, size) graphics::strwidth(s, cex = size / ps, family = family)
  fits <- function(s, size) width(s, size) <= avail

  if (is.na(text) || !nzchar(text) || !is.finite(avail) || avail <= 0) {
    return(list(text = text, pt = pt))
  }
  asked <- width(text, pt)
  if (!is.finite(asked) || asked <= 0 || asked <= avail) {
    return(list(text = text, pt = pt))
  }

  if (fits(text, min_pt)) {
    # Width is proportional to size, except on a device such as `pdf()` that rounds sizes.
    # There, look for the largest size that does fit.
    size <- min(max(pt * avail / asked, min_pt), pt)
    if (!fits(text, size)) {
      too_large <- size
      size <- min_pt
      while (too_large - size > 1e-4) {
        middle <- (size + too_large) / 2
        if (fits(text, middle)) size <- middle else too_large <- middle
      }
    }
    return(list(text = text, pt = size))
  }

  # The largest number of characters that fit with the ellipsis after them, but two at the
  # least, so that something is left of the text.
  n <- nchar(text)
  keep <- 0L
  too_many <- n
  while (too_many - keep > 1L) {
    middle <- (keep + too_many) %/% 2L
    if (fits(paste0(substr(text, 1L, middle), ellipsis), min_pt)) {
      keep <- middle
    } else {
      too_many <- middle
    }
  }
  list(text = paste0(substr(text, 1L, max(keep, min(2L, n))), ellipsis), pt = min_pt)
}

#' Draw the title, the subtitle and the note
#'
#' The caller's `par(las = )` is meant for the labels of axes. Here it would put the text on
#' its side, outside of its margin.
#'
#' @inheritParams base_mai
#' @param opts From [paint_opts()].
#'
#' @keywords internal
#' @noRd
draw_bands <- function(graph_title, graph_subtitle, note, opts,
                       title_pt = 12, subtitle_pt = 9, note_pt = 8) {
  ps <- graphics::par("ps")
  # From the left edge of the plot region to the right edge of the panel.
  left <- graphics::par("usr")[[1L]]
  avail <- graphics::grconvertX(1, "nfc", "user") - left
  band <- function(text, pt, side, line, col = graphics::par("col")) {
    if (has_text(text)) {
      fitted <- fit_band(text, pt, avail, ps, opts$family, min_pt = opts$min_pt)
      graphics::mtext(
        fitted$text,
        side = side, line = line, at = left, adj = 0, las = 0,
        cex = fitted$pt / ps, col = col, family = opts$family
      )
    }
  }
  # The title sits above the subtitle. A subtitle that was made smaller takes up the same
  # height, because that is what `base_mai()` made room for.
  line_in <- graphics::par("csi") * graphics::par("mex")
  above <- if (has_text(graph_subtitle)) line_height(subtitle_pt) / line_in else 0
  band(graph_subtitle, subtitle_pt, side = 3, line = 0.25)
  band(graph_title, title_pt, side = 3, line = 0.25 + above)
  band(note, note_pt, side = 1, line = note_line, col = note_ink)
  invisible(NULL)
}

# The drawing -------------------------------------------------------------------

#' Draw a fitted cell table into the current plot window
#'
#' Borders are solid and text is level, whatever the caller has set `par(lty = )` and
#' `par(srt = )` to.
#'
#' @param resolved From [paint_resolve()].
#' @param opts From [paint_opts()].
#'
#' @keywords internal
#' @noRd
draw_base <- function(resolved, opts) {
  # Inches from the corner of the plot region, in the units of the plot. One factor does
  # for both directions, because the window was opened with `asp = 1`.
  usr <- graphics::par("usr")
  per_inch <- (usr[[2L]] - usr[[1L]]) / graphics::par("pin")[[1L]]
  ux <- function(inches) usr[[1L]] + inches * per_inch
  uy <- function(inches) usr[[3L]] + inches * per_inch

  boxed <- boxed_cells(resolved$cells)
  square <- boxed[boxed$radius <= 0, , drop = FALSE]
  round <- boxed[boxed$radius > 0, , drop = FALSE]
  if (nrow(square) > 0L) {
    graphics::rect(
      xleft = ux(square$xl), ybottom = uy(square$yb),
      xright = ux(square$xr), ytop = uy(square$yt),
      col = square$fill, border = square$border, lwd = square$lwd, lty = "solid"
    )
  }
  for (k in seq_len(nrow(round))) {
    cell <- round[k, ]
    shape <- rounded_rect_xy(cell$xl, cell$yb, cell$xr, cell$yt, cell$radius)
    # `polygon()` does not accept a weight of 0, even without a border.
    graphics::polygon(
      x = ux(shape$x), y = uy(shape$y),
      col = cell$fill, border = cell$border, lwd = max(cell$lwd, 1), lty = "solid"
    )
  }

  inked <- inked_cells(resolved$cells)
  if (nrow(inked) == 0L) {
    return(invisible(NULL))
  }
  # `cex` is relative to the font size of the device.
  cex <- inked$fontsize / (graphics::par("ps") * graphics::par("cex"))
  span <- function(text, start, col) {
    graphics::text(
      x = ux(inked$x + start), y = uy(inked$y), labels = text,
      adj = c(0, 0.5), srt = 0, cex = cex, col = col, family = opts$family,
      font = ifelse(inked$fontface == "bold", 2L, 1L)
    )
  }
  span(inked$sig, inked$dx_sig, inked$ink)
  span(inked$insig, inked$dx_insig, opts$grey)
  invisible(NULL)
}

#' Draw a cell table with base graphics
#'
#' The size of the drawing area is known only after the margins are set, so the table is
#' fitted here and not by the caller.
#'
#' @param cells A cell table, from [paint_cells()].
#' @param col_w Column widths in row heights, from [column_widths()].
#' @param n_row Number of drawn rows.
#' @param opts From [paint_opts()].
#' @param measure How to measure text. `NULL` asks the device.
#' @param graph_title,graph_subtitle,note Text to draw around the drawing, or `NULL`.
#' @param warn_floor Warn when the text comes out smaller than `opts$min_pt`?
#' @param title_pt,subtitle_pt,note_pt Font sizes of the text around the drawing, in points.
#'
#' @return What [paint_resolve()] returns, with `usr` and `pin` of the device and the
#'   `graph_title`, `graph_subtitle` and `note` that were drawn. Invisibly.
#'
#' @keywords internal
#' @noRd
render_base <- function(cells, col_w, n_row,
                        opts = paint_opts(),
                        measure = NULL,
                        graph_title = NULL,
                        graph_subtitle = NULL,
                        note = NULL,
                        warn_floor = TRUE,
                        title_pt = 12,
                        subtitle_pt = 9,
                        note_pt = 8) {
  # With `cex` and `mex` at 1, a font size in points and a margin in inches mean what they
  # say.
  caller <- note_par()
  on.exit(restore_par(caller), add = TRUE)

  open_panel(base_mai(
    graph_title, graph_subtitle, note,
    title_pt = title_pt, subtitle_pt = subtitle_pt, note_pt = note_pt, csi = caller$line
  ))
  # One unit is one row height. `asp = 1` keeps the cells in shape, and `"i"` keeps R from
  # adding a margin of its own, which would shift everything `draw_base()` places.
  graphics::plot.window(
    xlim = c(0, sum(col_w)), ylim = c(0, n_row),
    asp = 1, xaxs = "i", yaxs = "i"
  )

  # The expression sees the variables of this function, also when it is drawn again.
  resolved <- grDevices::recordGraphics(
    {
      graphics::par(cex = 1)
      graphics::par(mex = 1)
      res <- paint_resolve(
        cells, col_w, n_row,
        panel = panel_base(),
        measure = if (is.null(measure)) measure_base(opts$family) else measure,
        opts = opts
      )
      draw_base(res, opts)
      draw_bands(
        graph_title, graph_subtitle, note, opts,
        title_pt = title_pt, subtitle_pt = subtitle_pt, note_pt = note_pt
      )
      c(res, list(usr = graphics::par("usr"), pin = graphics::par("pin")))
    },
    list(),
    environment()
  )
  resolved$graph_title <- graph_title
  resolved$graph_subtitle <- graph_subtitle
  resolved$note <- note

  # Outside of the recorded expression, so that a plot that is drawn again does not warn
  # again.
  if (warn_floor && resolved$floored) {
    warning(floor_message(resolved, opts, dev_in = grDevices::dev.size("in")), call. = FALSE)
  }
  invisible(resolved)
}
