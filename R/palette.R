# Colours.
#
# `paint_cells()` writes the colours of the classic look into the cell table, by name:
# "black" for a value, "red" for an `NA`, "lemonchiffon" for a highlight. A palette puts
# its own colours in their place. `paint_resolve()` does that for both renderers, so they
# cannot draw a cell in different colours.
#
# The classic palette is `NULL`, and with it nothing is replaced. There is no list of its
# colours that could come to differ from the ones in the table.

#' The palettes
#'
#' Each has a colour for these roles:
#'
#' \describe{
#'   \item{`value`, `na`, `special`}{A value, an `NA`, and an `Inf` or `NaN`.}
#'   \item{`insig`}{The digits of a number that come after `sigfig`.}
#'   \item{`label`, `label2`}{The labels around the cells, and the quieter ones: the index
#'     inside a cell, the type of a column, and the `"..."`.}
#'   \item{`grid`, `outline`}{The border of a cell, and of the whole block.}
#'   \item{`bg`, `highlight`, `header`}{Behind a value, a highlighted value, and the
#'     headings.}
#' }
#'
#' @keywords internal
#' @noRd
.paintr_palette_defs <- list(
  mint = list(
    value = "#1A1A1E", na = "#DC2626", special = "#2563EB",
    insig = "#C2C2C9", label = "#6B7178", label2 = "#9BA1A9",
    grid = "#CBD1D8", outline = "#AEB5BE",
    bg = "#FFFFFF", highlight = "#CFF0E2", header = "#F4F7F8"
  ),
  slate = list(
    value = "#232A31", na = "#C0392B", special = "#2563EB",
    insig = "#B7C0CB", label = "#5B6673", label2 = "#8A94A0",
    grid = "#E1E6EB", outline = "#AAB4BF",
    bg = "#FFFFFF", highlight = "#E4EFFB", header = "#F1F5F9"
  ),
  warm = list(
    value = "#2B2A28", na = "#B23A2E", special = "#3C6DA6",
    insig = "#C4BCAE", label = "#6E665B", label2 = "#9A9184",
    grid = "#EBE6DC", outline = "#C3B9A8",
    bg = "#FDFCFA", highlight = "#FBE7B6", header = "#F6F2EA"
  )
)

#' Look up the palette that `palette` asks for
#'
#' @param palette `NULL` for the one in `getOption("paintr.palette")`, the name of a
#'   palette, or a list with a colour for every role. `header` may be left out of the
#'   list, and is then the colour of the `grid`.
#'
#' @return A list of colours, or `NULL` for the classic look.
#'
#' @keywords internal
#' @noRd
resolve_palette <- function(palette = NULL) {
  if (is.null(palette)) {
    palette <- getOption("paintr.palette", "mint")
  }
  if (is.list(palette)) {
    missing <- setdiff(names(.paintr_palette_defs$mint), c(names(palette), "header"))
    if (length(missing) > 0L) {
      stop(
        "A custom `palette` list is missing the colour role",
        if (length(missing) != 1L) "s", ": ", paste(missing, collapse = ", "), ".",
        call. = FALSE
      )
    }
    if (is.null(palette$header)) {
      palette$header <- palette$grid
    }
    roles <- names(.paintr_palette_defs$mint)
    unknown <- roles[!vapply(palette[roles], is_color, logical(1))]
    if (length(unknown) > 0L) {
      stop(
        "Every role in a custom `palette` list needs one colour that R knows. ",
        "These have none: ", paste(unknown, collapse = ", "), ".",
        call. = FALSE
      )
    }
    return(palette)
  }
  if (identical(palette, "classic")) {
    return(NULL)
  }
  one <- is.character(palette) && length(palette) == 1L && !is.na(palette)
  if (!one || !palette %in% names(.paintr_palette_defs)) {
    stop(
      "`palette` must be one of \"mint\", \"slate\", \"warm\", \"classic\", or a named ",
      "list of colours", if (one) paste0("; got \"", palette, "\""), ".",
      call. = FALSE
    )
  }
  .paintr_palette_defs[[palette]]
}

#' Put the colours of a palette into a cell table
#'
#' @param cells A cell table.
#' @param pal From [resolve_palette()]. `NULL` changes nothing.
#'
#' @return The cell table.
#'
#' @keywords internal
#' @noRd
apply_palette <- function(cells, pal) {
  if (is.null(pal)) {
    return(cells)
  }
  # A colour that is not in the list, such as one the caller chose, stays as it is.
  swap <- function(colour, new) {
    known <- colour %in% names(new)
    colour[known] <- unlist(new[colour[known]], use.names = FALSE)
    colour
  }
  cells$ink <- swap(cells$ink, list(
    black = pal$value, red = pal$na, blue = pal$special,
    grey30 = pal$label, grey40 = pal$label, grey50 = pal$label2
  ))
  cells$fill <- swap(cells$fill, list(
    white = pal$bg, lemonchiffon = pal$highlight, headerband = pal$header
  ))
  # Both borders are black in the table. The heavy one goes around a block.
  heavy <- cells$lwd >= outline_lwd
  cells$border[heavy] <- swap(cells$border[heavy], list(black = pal$outline))
  cells$border[!heavy] <- swap(cells$border[!heavy], list(black = pal$grid))
  cells
}

#' A colour that the caller chose, in a form that no palette replaces
#'
#' [apply_palette()] knows the colours it has to replace by their names, and `"white"` and
#' `"lemonchiffon"` are two of them. Written in hexadecimal the colour is the same, and
#' is left alone.
#'
#' @param color Anything [grDevices::col2rgb()] accepts, or `NULL`.
#' @param arg The name of the argument, for the error message.
#'
#' @return The colour in hexadecimal. `NA`, no colour, and `NULL` are returned as they are.
#'   0, the colour behind the plot, becomes `NA`, because nothing is seen of either.
#'
#' @keywords internal
#' @noRd
chosen_color <- function(color, arg) {
  if (is.null(color)) {
    return(NULL)
  }
  if (!all(vapply(color, is_color, logical(1)))) {
    stop(
      "`", arg, "` must be a colour that R knows, such as \"gold\" or \"#FFD700\".",
      call. = FALSE
    )
  }
  color[color %in% 0] <- NA
  rgb <- grDevices::col2rgb(color, alpha = TRUE)
  out <- grDevices::rgb(t(rgb[1:3, , drop = FALSE]), alpha = rgb[4, ], maxColorValue = 255)
  out[is.na(color)] <- NA
  out
}
