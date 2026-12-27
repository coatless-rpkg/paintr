# How large a device has to be.
#
# paintr cannot make a device larger. R has no function for it, and `dev.new()` would open a
# second one: in knitr the figure would come out empty, and in a script a stray
# `Rplots.pdf` would appear. So `paint_size()` works out the size and leaves the rest to the
# user. It opens no device itself, for the same reasons.

#' How large a device a picture needs
#'
#' `paint_size()` gives the size of device at which the text of a picture comes out just
#' large enough to read easily. It is meant for data that is too large for the device you
#' have. It does not open a device or change one.
#'
#' The result is the smallest size that works, so round it up. Text in another font than a
#' monospaced one can need a little more or less.
#'
#' @param data What you want to draw: a vector, matrix, data frame, list or array.
#' @param ... The arguments that you will give to the painter, if they change what is
#'   drawn: `show_indices`, `show_all`, `max_rows`, `layout`, `summarise` and so on.
#' @param min_pt The font size to aim for, in points. Default: `5`, the size below which
#'   the painters warn.
#' @param family Has no effect. The size is always worked out for a monospaced font.
#' @param units Units of the result: `"in"` (the default), `"cm"` or `"px"`.
#' @param dpi Pixels per inch, for `units = "px"`. Default: `96`.
#'
#' @return A named vector with the `width` and `height`. They are rounded up, to a tenth of
#'   an inch or centimetre, or to a whole pixel.
#'
#' @examples
#' # How large a device does a 20 by 20 matrix need, drawn in full?
#' paint_size(matrix(1:400, nrow = 20), show_all = TRUE)
#'
#' # In pixels
#' paint_size(iris, show_all = TRUE, units = "px")
#'
#' # In inches, the result fits straight into a call that opens a device
#' size <- paint_size(iris, show_all = TRUE)
#' file <- tempfile(fileext = ".pdf")
#' pdf(file, width = size[["width"]], height = size[["height"]])
#' paint_data_frame(iris, show_all = TRUE)
#' invisible(dev.off())
#'
#' # For a chunk in a document, give the two numbers as `fig.width` and `fig.height`.
#' @family painters
#' @export
paint_size <- function(data, ...,
                       min_pt = 5,
                       family = "mono",
                       units = c("in", "cm", "px"),
                       dpi = 96) {
  units <- match.arg(units)
  if (!is_number(min_pt) || min_pt <= 0) {
    stop("`min_pt` must be a single positive number.", call. = FALSE)
  }
  if (!is_number(dpi) || dpi <= 0) {
    stop("`dpi` must be a single positive number.", call. = FALSE)
  }

  args <- list(...)
  if (is.null(args$ellipsis)) {
    args$ellipsis <- getOption("paintr.ellipsis", "...")
  }
  cells <- do.call(paint_cells, c(list(data = data), args))
  col_w <- column_widths(cells)
  n_row <- attr(cells, "n_row")

  # The font size that fits is proportional to the size of the drawing, as long as there
  # is no largest one. So the size that fits when a row is one inch high tells how high it
  # has to be.
  measure <- measure_mono()
  opts <- paint_opts(min_pt = min_pt, max_pt = Inf)
  row_in <- min_pt / fit_fontsize(cells, col_w, u = 1, measure = measure, opts = opts)
  if (!is.finite(row_in) || row_in <= 0) {
    stop("Cannot compute a size for this data: it demands no space.", call. = FALSE)
  }

  # The painters draw text around the drawing, which needs room above and below. For a
  # single narrow column, it is also the widest thing there is.
  title <- paste0("Data Object: ", deparse(substitute(data))[[1L]])
  subtitle <- describe_data(data)
  note <- attr(cells, "note")
  mai <- base_mai(title, subtitle, note)
  width <- max(row_in * sum(col_w), base_chrome_w(title, subtitle, note, measure))
  size <- c(
    width = width + mai[[2L]] + mai[[4L]],
    height = row_in * n_row + mai[[1L]] + mai[[3L]]
  )
  switch(
    units,
    "in" = ceiling(size * 10) / 10,
    "cm" = ceiling(size * 2.54 * 10) / 10,
    "px" = ceiling(size * dpi)
  )
}
