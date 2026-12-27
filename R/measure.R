# Measuring the drawing area and the text.
#
# To fit a picture, `paint_resolve()` has to know how large the drawing area is and how
# wide strings are. Base graphics and grid each have their own way to ask the device. A
# third way asks no device at all, and is there for `paint_size()` and for the tests.
#
# Everything is in inches.

# The drawing area --------------------------------------------------------------

#' The size of the drawing area
#'
#' `panel_base()` and `panel_grid()` ask the current device, and have to be called when the
#' area is final: after the margins are set, or while grid is drawing. `panel_fake()` makes
#' one up.
#'
#' @param w_in,h_in Width and height, in inches.
#'
#' @return A list with `w_in` and `h_in`.
#'
#' @keywords internal
#' @noRd
panel_base <- function() {
  pin <- graphics::par("pin")
  list(w_in = pin[[1L]], h_in = pin[[2L]])
}

#' @rdname panel_base
#' @keywords internal
#' @noRd
panel_grid <- function() {
  list(
    w_in = grid::convertWidth(grid::unit(1, "npc"), "inches", valueOnly = TRUE),
    h_in = grid::convertHeight(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  )
}

#' @rdname panel_base
#' @keywords internal
#' @noRd
panel_fake <- function(w_in, h_in) {
  if (!is_number(w_in) || !is_number(h_in) || w_in <= 0 || h_in <= 0) {
    stop("`w_in` and `h_in` must each be a single positive number.")
  }
  list(w_in = as.double(w_in), h_in = as.double(h_in))
}

# Text --------------------------------------------------------------------------

# The height of a line does not depend on what it says, so one string stands for all.
height_ref <- "Mg"

#' Ways to measure text
#'
#' `measure_base()` and `measure_grid()` ask the current device, and give the same answer.
#'
#' `measure_mono()` calculates. It takes every character to be 0.6 times as wide as the
#' font size, which is exact for Courier. It is not used to draw, because the font of a
#' device can be different.
#'
#' @param family Font family. `measure_mono()` ignores it.
#' @param char_em,line_em Width of a character and height of a line, relative to the font
#'   size.
#'
#' @return A list of two functions of the strings `s` and one font size `pt`: `w` gives
#'   the width of each string and `h` the height. An empty or missing string has no width.
#'
#' @keywords internal
#' @noRd
measure_base <- function(family = "mono") {
  force(family)
  # `cex` is relative to the font size of the device.
  cex <- function(pt) pt / graphics::par("ps")
  list(
    w = function(s, pt) {
      measure_distinct(s, function(u) {
        graphics::strwidth(u, units = "inches", cex = cex(pt), family = family)
      })
    },
    h = function(s, pt) {
      line <- graphics::strheight(height_ref, units = "inches", cex = cex(pt), family = family)
      rep(line, length(s))
    }
  )
}

#' @rdname measure_base
#' @keywords internal
#' @noRd
measure_grid <- function(family = "mono") {
  force(family)
  text <- function(s, pt) {
    grid::textGrob(s, gp = grid::gpar(fontsize = pt, fontfamily = family))
  }
  width <- function(s, pt) {
    grid::convertWidth(grid::grobWidth(text(s, pt)), "inches", valueOnly = TRUE)
  }
  list(
    w = function(s, pt) {
      # The width of a grob with several strings is that of the widest, so they are
      # measured one by one.
      measure_distinct(s, vapply, FUN = width, FUN.VALUE = numeric(1), pt = pt)
    },
    h = function(s, pt) {
      line <- grid::convertHeight(
        grid::grobHeight(text(height_ref, pt)), "inches",
        valueOnly = TRUE
      )
      rep(line, length(s))
    }
  )
}

#' @rdname measure_base
#' @keywords internal
#' @noRd
measure_mono <- function(family = "mono", char_em = 0.6, line_em = 1) {
  force(char_em)
  force(line_em)
  list(
    w = function(s, pt) {
      # `nchar(NA)` is 2.
      ifelse(is.na(s), 0, nchar(s, type = "chars")) * char_em * pt / 72
    },
    h = function(s, pt) rep(line_em * pt / 72, length(s))
  )
}

#' Measure every distinct string once
#'
#' A table repeats many strings, and asking a device takes time.
#'
#' @param s A character vector.
#' @param width A function that gives the widths of a character vector.
#' @param ... Arguments for `width`.
#'
#' @return A width for each string, `0` for one that is empty or missing.
#'
#' @keywords internal
#' @noRd
measure_distinct <- function(s, width, ...) {
  out <- numeric(length(s))
  drawn <- which(!is.na(s) & nzchar(s))
  if (length(drawn) > 0L) {
    distinct <- unique(s[drawn])
    out[drawn] <- unname(width(distinct, ...))[match(s[drawn], distinct)]
  }
  out
}

#' Measure strings that are drawn at different sizes
#'
#' @param w A function that gives the widths of strings at one size, as in
#'   [measure_base()].
#' @param s A character vector.
#' @param pt A font size for each string.
#'
#' @return A width for each string.
#'
#' @keywords internal
#' @noRd
measure_sizes <- function(w, s, pt) {
  out <- numeric(length(s))
  for (size in unique(pt)) {
    here <- which(pt == size)
    out[here] <- w(s[here], size)
  }
  out
}
