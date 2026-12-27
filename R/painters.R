# The path that every painter takes.
#
# A painter is an argument list and one line: it hands its own frame to
# `paint_picture()` or `gpaint_picture()`. Both describe the same picture with
# `build_picture()` and differ only in the renderer they give it to, so the two
# backends cannot come to draw different things.
#
# The title is why the frame is handed over, rather than the arguments one by one.
# Its default is `deparse(substitute(data))`, and `substitute()` looks in the frame
# it is written in. That default has to stay in the painter's own arguments: the same
# line one function further down would title every picture "Data Object: data".

#' Draw a painter's picture with base graphics
#'
#' @param structure Which structure the painter draws. See [painter_shape()].
#' @param frame The painter's own frame, from `environment()`.
#'
#' @return The list that [render_base()] returns, invisibly.
#'
#' @keywords internal
#' @noRd
paint_picture <- function(structure, frame) {
  p <- build_picture(structure, frame)
  invisible(render_base(
    p$cells, p$col_w, p$n_row,
    opts = p$opts,
    graph_title = p$graph_title,
    graph_subtitle = p$graph_subtitle,
    note = p$note,
    warn_floor = p$warn_floor
  ))
}

#' Draw a painter's picture with ggplot2
#'
#' ggplot2 is a suggested package, so this asks for it before doing any work.
#'
#' @inheritParams paint_picture
#'
#' @return A `ggplot` object.
#'
#' @keywords internal
#' @noRd
gpaint_picture <- function(structure, frame) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Please make sure `ggplot2` is installed to use this function.", call. = FALSE)
  }
  gpaint_skin(build_picture(structure, frame))
}

#' Describe the picture that a painter was asked for
#'
#' Checks the data, then reads the painter's other arguments from its frame by name.
#' An argument that [paint_cells()] also has is passed on without being mentioned
#' here, so a new one is added to the painters and to `paint_cells()` only.
#'
#' @inheritParams paint_picture
#'
#' @return A list: the cell table `cells`, its column widths `col_w`, the number of
#'   drawn rows `n_row`, the layout options `opts`, whether to `warn_floor`, and the
#'   text around the drawing, `graph_title`, `graph_subtitle` and `note`, each `NULL`
#'   when it is not drawn.
#'
#' @keywords internal
#' @noRd
build_picture <- function(structure, frame) {
  shape <- painter_shape(structure)
  # R would name a function in here as the one that the argument is missing from.
  if (evalq(missing(data), frame)) {
    stop("argument \"data\" is missing, with no default", call. = FALSE)
  }
  data <- frame$data
  if (!shape$accepts(data)) {
    stop(
      "Please double-check the data supplied is of ", shape$noun, " type.",
      call. = FALSE
    )
  }
  if (!is.null(shape$dimnames)) {
    check_lanes(frame$show_dimnames, shape$dimnames, "show_dimnames")
  }

  highlight_area <- resolve_highlight_area(
    data, frame$highlight_area,
    rows = frame$highlight_rows,
    columns = frame$highlight_columns,
    locations = frame$highlight_locations
  )
  opts <- paint_opts(
    family = frame$family, fontsize = frame$fontsize, palette = frame$palette
  )

  # The arguments are passed on as symbols and evaluated in the painter's frame, so an
  # error quotes `data = data` and not the whole object. The others are worked out here.
  # One that is `NULL` is left out, and `paint_cells()` then uses its default.
  shared <- intersect(names(formals(paint_cells)), names(frame))
  args <- sapply(shared, as.name, simplify = FALSE)
  args$highlight_area <- highlight_area
  args$highlight_color <- chosen_color(frame$highlight_color, "highlight_color")
  # The header card belongs to the refined palettes. Classic has no palette.
  args$styled <- !is.null(opts$palette)
  args$ellipsis <- getOption("paintr.ellipsis", "...")
  cells <- do.call("paint_cells", args, envir = frame)
  note <- attr(cells, "note")

  list(
    cells = cells,
    col_w = column_widths(cells),
    n_row = attr(cells, "n_row"),
    opts = opts,
    graph_title = frame$graph_title,
    graph_subtitle = resolve_subtitle(frame$graph_subtitle, shape$subtitle(data)),
    note = if (is.na(note)) NULL else note,
    warn_floor = isTRUE(getOption("paintr.warn_floor", TRUE))
  )
}

#' What differs between the painters of the five structures
#'
#' @param structure `"vector"`, `"matrix"`, `"data.frame"`, `"list"` or `"array"`.
#'
#' @return A list: `accepts`, the type check; `noun`, which completes the message for
#'   data that fails it; `subtitle`, which writes the default subtitle; and, for a matrix,
#'   the `dimnames` it can be asked for. The cell builder treats a matrix as an array and
#'   would let `"slice"` through.
#'
#' @keywords internal
#' @noRd
painter_shape <- function(structure) {
  switch(
    structure,
    vector = list(
      accepts = is_paint_vector, noun = "a `vector`", subtitle = vector_subtitle
    ),
    matrix = list(
      accepts = is.matrix, noun = "a `matrix`", subtitle = dims_subtitle,
      dimnames = c("none", "row", "column", "all")
    ),
    data.frame = list(
      accepts = is.data.frame, noun = "a `data.frame`", subtitle = dims_subtitle
    ),
    list = list(
      accepts = is_paint_list, noun = "a `list`", subtitle = list_subtitle
    ),
    array = list(
      accepts = is_paint_array, noun = "an `array`", subtitle = array_subtitle
    )
  )
}

#' The default subtitle for any data that can be drawn
#'
#' @keywords internal
#' @noRd
describe_data <- function(data) {
  # A matrix comes before an array, which it is too.
  shapes <- lapply(c("vector", "matrix", "data.frame", "list", "array"), painter_shape)
  Find(function(shape) shape$accepts(data), shapes)$subtitle(data)
}

#' Wrap a picture in a ggplot object
#'
#' The whole ggplot2 backend. The plot is a shell: one `annotation_custom()` holds the
#' grob that draws every cell, over a 0 to 1 coordinate system that means nothing.
#'
#' There is no `ggproto()` object, on purpose. One defined at the top level would be
#' built when paintr is loaded, and the package could not load without ggplot2.
#'
#' @param picture From [build_picture()].
#'
#' @return A `ggplot` object.
#'
#' @keywords internal
#' @noRd
gpaint_skin <- function(picture) {
  ggplot2::ggplot() +
    ggplot2::annotation_custom(
      paintr_grob(
        picture$cells,
        picture$col_w,
        picture$n_row,
        opts = picture$opts,
        warn_floor = picture$warn_floor
      )
    ) +
    # These pin the panel to the region that the annotation fills. The grob keeps its
    # own cells square, so there is no `coord_fixed()`.
    ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
    # The base backend shrinks its title to fit the page. Here the title belongs to the
    # theme, so its size is left to the user.
    ggplot2::labs(
      title = picture$graph_title,
      subtitle = picture$graph_subtitle,
      caption = picture$note
    ) +
    ggplot2::theme_void() +
    # A caption is right aligned by default; the base backend draws the note at the left.
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
}

#' Turn whichever highlight arguments were given into one mask
#'
#' `highlight_rows`, `highlight_columns` and `highlight_locations` are a shorter way to
#' write `highlight_area`. They go through [highlight_data()], so they accept what it
#' accepts and fail the way it fails.
#'
#' @param data The structure being drawn.
#' @param highlight_area A mask, or `NULL`.
#' @param rows,columns,locations The shorthand selections, or `NULL`.
#'
#' @return A logical mask, or `NULL` when nothing was asked for.
#'
#' @keywords internal
#' @noRd
resolve_highlight_area <- function(data, highlight_area,
                                   rows = NULL, columns = NULL, locations = NULL) {
  shorthand <- !is.null(rows) || !is.null(columns) || !is.null(locations)
  if (!shorthand) {
    return(highlight_area)
  }
  if (!is.null(highlight_area)) {
    stop(
      "Supply either `highlight_area` or the ",
      "`highlight_rows`/`columns`/`locations` arguments, not both.",
      call. = FALSE
    )
  }
  highlight_data(data, rows = rows, columns = columns, locations = locations)
}

# What each painter accepts -----------------------------------------------------
#
# `highlight_data()` has to accept the same things: a structure that can be drawn can
# be highlighted, and one that cannot is refused by both.

#' Is this something `paint_vector()` draws?
#'
#' Any atomic data without a `dim`, whatever class it carries. `is.vector()` is not the
#' test, because it is `FALSE` for a factor and for a date.
#'
#' `NULL` is named because `is.atomic(NULL)` was `TRUE` before R 4.4.0.
#'
#' @keywords internal
#' @noRd
is_paint_vector <- function(x) {
  !is.null(x) && is.atomic(x) && is.null(dim(x))
}

#' Is this something `paint_list()` draws?
#'
#' A bare list only. `is.list()` is also `TRUE` for a `POSIXlt`, an `lm` and every other
#' object that keeps its parts in a list, and those would be drawn as their internals: a
#' date-time as eleven columns of seconds, minutes and hours.
#'
#' The class is read with `attr()` because `class()` answers for a bare list too. The
#' `dim` is checked because a list can have one, and is then a grid of list cells.
#'
#' @keywords internal
#' @noRd
is_paint_list <- function(x) {
  is.list(x) && is.null(attr(x, "class")) && is.null(dim(x))
}

#' Is this something `paint_array()` draws?
#'
#' An atomic array of two dimensions or more. A matrix is an array with one slice, so it
#' is accepted and draws as [paint_matrix()] draws it. A one-dimensional array has no
#' second axis to lay out.
#'
#' @keywords internal
#' @noRd
is_paint_array <- function(x) {
  !is.data.frame(x) && !is.list(x) && is.array(x) && length(dim(x)) >= 2L
}
