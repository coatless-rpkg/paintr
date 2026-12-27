#' Draw a list, one column per element
#'
#' `paint_list()` draws a list with base graphics, on the current device. `gpaint_list()`
#' draws the same picture as a `ggplot` object.
#'
#' A data frame is a list whose elements share a length, and this is the picture that
#' shows it. `paint_list(list(a = 1:3, b = 4:6))` and
#' `paint_data_frame(data.frame(a = 1:3, b = 4:6))` draw the same block of cells. Shorten
#' one element and the block is no longer a rectangle.
#'
#' \if{html}{\figure{diagram-list.svg}{options: width="600" alt="Two pictures side by side. On the left is a list. Its element name has three values, age has two and member has one, so the columns end at different heights and the space below the shorter ones is empty. On the right is a data frame with the same names. Every column has three values, so every row is full."}}
#'
#' Each element is formatted on its own, as a column of a data frame is. An element that is
#' not a plain vector is drawn as one grey cell that says what it is, such as
#' `<list [2]>`, `<int [2 x 2]>` or `<df [5 x 3]>`. What is inside a nested list is not
#' drawn.
#'
#' @param data A list without a class. An `lm`, a `t.test()` result and other objects that
#'   keep their parts in a list are refused, because their parts are not a picture of them.
#' @param summarise Draw each element as one cell that says what it is, such as
#'   `<int [3]>`, instead of one cell per value? Default: `FALSE`. This suits a list with
#'   many elements, or with long ones.
#' @param show_indices Draw the expression `[[j]][i]` inside each cell (`"cell"` or
#'   `"all"`), or not (`"none"`, the default). `l[2]` is a list, `l[[2]]` is the element,
#'   and `l[[2]][3]` is a value in it. There are no row labels, because values that sit
#'   side by side in a list do not belong to one record, as they do in a data frame.
#' @param show_types Draw the type of each element, such as `<dbl>` or `<chr>`? Default:
#'   `TRUE`.
#' @param show_names Draw the name of each element? Default: `TRUE`. As `print()` does, a
#'   named element is labelled `$a` and an unnamed one `[[2]]`.
#' @param name_align,type_align Where the names and the types sit over their column:
#'   `"center"` (the default), `"left"` or `"right"`. The values keep an alignment of their
#'   own.
#' @param highlight_area Which cells to fill: a logical matrix with a row for each position
#'   and a column for each element, as deep as the longest element. [highlight_data()] and
#'   its helpers build it. A single `TRUE` or `FALSE` applies to every cell, and `NA`
#'   counts as `FALSE`. `NULL` (the default) fills nothing.
#' @param highlight_rows,highlight_columns,highlight_locations A shorter way to write
#'   `highlight_area`. `highlight_columns` selects elements, by name or number,
#'   `highlight_rows` selects positions within them, and `highlight_locations` selects
#'   single cells. Used together, they fill every cell that any of them selects. They cannot
#'   be combined with `highlight_area`.
#' @param max_rows Most values to draw of one element before its middle is left out.
#'   Default: `10`. Each element is asked on its own, so a short one next to a long one is
#'   drawn whole.
#' @param max_cols Most elements to draw before the middle ones are left out. Default: `8`.
#' @param gap Empty space to leave between the columns, in column widths. Default: `0`. A
#'   gap shows a list as separate vectors rather than a grid, so no border is drawn around
#'   the block.
#' @inheritParams paint_matrix
#'
#' @return
#' `paint_list()` returns a description of the picture it drew, invisibly. See
#' [paint_matrix()] for what is in it. `gpaint_list()` returns a `ggplot` object.
#'
#' @section What the heavy border means:
#' Every painter draws a heavy border around the cells when they form a rectangle. For a
#' list, that is when its elements share a length, which is when the list could be a data
#' frame. A list with elements of different lengths has no heavy border. With
#' `summarise = TRUE` every element is one cell, so the border is there.
#'
#' @inheritSection paint_matrix Adding to the ggplot2 version
#'
#' @family painters
#' @rdname paint-list
#' @export
#' @examples
#' # The elements of a list can have different lengths and types
#' trip <- list(day = 1:4, city = "Oslo", rain = c(TRUE, FALSE, NA))
#' paint_list(trip)
#'
#' # The expression that reaches each value
#' paint_list(trip, show_indices = "cell")
#'
#' # Highlight an element by name
#' paint_list(trip, highlight_columns = "rain")
#'
#' # Elements that share a length draw as the data frame they could be
#' paint_list(list(a = 1:3, b = 4:6))
#' paint_data_frame(data.frame(a = 1:3, b = 4:6))
#'
#' # Space the columns apart to show separate vectors
#' paint_list(list(a = 1:3, b = 4:6), gap = 0.5)
#'
#' # One cell per element: what a large or nested list holds
#' paint_list(list(ids = 1:40, letters, grid = matrix(1:4, 2), more = list(1, 2)),
#'   summarise = TRUE
#' )
paint_list <- function(
    data,
    summarise = FALSE,
    show_indices = "none",
    highlight_area = NULL,
    highlight_color = NULL,
    graph_title = paste0("Data Object: ", deparse(substitute(data))),
    graph_subtitle = NULL,
    sigfig = 3L,
    subtle_digits = c("insignificant", "rounded", "none"),
    max_chars = 12L,
    max_rows = 10L,
    max_cols = 8L,
    show_all = FALSE,
    fontsize = NULL,
    family = "mono",
    palette = NULL,
    show_types = TRUE,
    show_names = TRUE,
    name_align = c("center", "left", "right"),
    type_align = c("center", "left", "right"),
    gap = 0,
    highlight_rows = NULL,
    highlight_columns = NULL,
    highlight_locations = NULL) {
  paint_picture("list", environment())
}

#' @rdname paint-list
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' # The same picture with ggplot2
#' gpaint_list(trip)
gpaint_list <- function(
    data,
    summarise = FALSE,
    show_indices = "none",
    highlight_area = NULL,
    highlight_color = NULL,
    graph_title = paste0("Data Object: ", deparse(substitute(data))),
    graph_subtitle = NULL,
    sigfig = 3L,
    subtle_digits = c("insignificant", "rounded", "none"),
    max_chars = 12L,
    max_rows = 10L,
    max_cols = 8L,
    show_all = FALSE,
    fontsize = NULL,
    family = "mono",
    palette = NULL,
    show_types = TRUE,
    show_names = TRUE,
    name_align = c("center", "left", "right"),
    type_align = c("center", "left", "right"),
    gap = 0,
    highlight_rows = NULL,
    highlight_columns = NULL,
    highlight_locations = NULL) {
  gpaint_picture("list", environment())
}

#' Describe a list as a grid
#'
#' One column for each element, as deep as the element is long. An element that is not a
#' plain vector takes one cell, which says what it is. With `summarise`, all of them do.
#' See [paint_cells()] for the parts of a grid.
#'
#' There are no labels beside the rows. In a data frame, what is side by side is one
#' record. In a list it is not, and a label would say that it is.
#'
#' @keywords internal
#' @noRd
list_grid <- function(data, highlight_area, show_indices, show_names, show_types,
                      summarise, gap, max_chars, ellipsis) {
  if (!is_number(gap) || !is.finite(gap) || gap < 0) {
    stop("`gap` must be a single non-negative number.", call. = FALSE)
  }
  size <- lengths(data, use.names = FALSE)
  check_size(
    max(length(data), sum(as.double(size))),
    paste(
      "The list has", length(data), "elements holding",
      format(sum(as.double(size)), scientific = FALSE), "values"
    )
  )
  show_indices <- check_lanes(
    show_indices, c("none", "cell", "all"), "show_indices",
    example = c("none", "cell")
  )
  whole <- isTRUE(summarise) | !vapply(data, elem_expands, logical(1), USE.NAMES = FALSE)

  # The mask has the shape of the data, however it is drawn. A cell that stands for a whole
  # element is highlighted when any of its values is.
  mask <- resolve_highlight(highlight_area, c(list_mask_rows(data), length(data)))
  for (j in which(whole)) {
    mask[1L, j] <- any(mask[seq_len(max(1L, size[[j]])), j])
  }

  list(
    depth = ifelse(whole, 1L, size),
    mask = mask,
    units = function(at) {
      Map(
        function(j, i) if (whole[[j]]) data[j] else strip_asis(data[[j]])[i],
        at$cols, at$each
      )
    },
    subscript = function(i, j) {
      ifelse(is.na(i), paste0("[[", j, "]]"), paste0("[[", j, "]][", i, "]"))
    },
    index = list(row = FALSE, column = FALSE, cell = any(show_indices != "none")),
    headings = if (isTRUE(show_names)) {
      function(j) list_header(names(data), j, max_chars, ellipsis)
    },
    types = if (isTRUE(show_types)) {
      function(j) vapply(j, function(k) elem_type(data[[k]]), character(1))
    },
    whole = whole,
    gap = gap,
    max_rows = 10L, max_cols = 8L,
    nouns = c("value", "element")
  )
}

#' Is this element of a list drawn with a cell for each value?
#'
#' A plain vector is. A matrix, a data frame or a list has a shape that a column of cells
#' would not show, and an element of length zero has no values to draw.
#'
#' `NULL` is named because `is.atomic(NULL)` was `TRUE` before R 4.4.0.
#'
#' @keywords internal
#' @noRd
elem_expands <- function(x) {
  !is.null(x) && is.atomic(x) && is.null(dim(x)) && length(x) > 0L
}

#' How many rows a list's highlight mask has
#'
#' As many as the longest element has values, and at least one, so that a list of nothing
#' but `NULL` has a mask too.
#'
#' @keywords internal
#' @noRd
list_mask_rows <- function(data) {
  max(1L, lengths(data, use.names = FALSE))
}

#' The heading over each element of a list
#'
#' What `print()` writes: `$a` for an element with a name and `[[2]]` for one without. An
#' element whose name cannot follow a `$` as it is gets `[["my name"]]`.
#'
#' @param nms The names of the list, or `NULL`.
#' @param j Which elements to write a heading for.
#' @param max_chars,ellipsis How to cut a long name short.
#'
#' @return A character vector as long as `j`.
#'
#' @keywords internal
#' @noRd
list_header <- function(nms, j, max_chars = 12L, ellipsis = "...") {
  out <- paste0("[[", j, "]]")
  if (!is.null(nms)) {
    nm <- normalize_names(nms)[j]
    short <- truncate_chr(nm, max_chars, ellipsis)
    out <- ifelse(
      !nzchar(nm), out,
      # Asked of the whole name, because cutting it short can change the answer.
      ifelse(nm == make.names(nm), paste0("$", short), paste0("[[\"", short, "\"]]"))
    )
  }
  out
}
