#' Is this a single number?
#'
#' `Inf` is one, `NA` is not.
#'
#' @keywords internal
#' @noRd
is_number <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x)
}

#' Is this a single colour that R knows?
#'
#' `NA` is one, and means that nothing is drawn. So is 0, which is the colour behind the
#' plot in base graphics, although `col2rgb()` does not know it.
#'
#' @keywords internal
#' @noRd
is_color <- function(x) {
  length(x) == 1L &&
    (x %in% 0 || tryCatch(is.matrix(grDevices::col2rgb(x)), error = function(e) FALSE))
}
