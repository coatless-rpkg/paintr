#' @description
#' Draw the contents of R data structures as pictures, for teaching and for learning.
#'
#' @details
#' paintr draws five structures: vectors, matrices, data frames, lists and arrays. There are
#' two functions for each. The one that starts with `paint_` draws with base graphics, and the
#' one that starts with `gpaint_` returns a 'ggplot2' object.
#'
#' Every value gets a cell of its own, in the place that it has in the data. Ask for labels
#' with `show_indices`: each label is the code that gets what it belongs to, so a picture can
#' be a lesson in indexing too.
#'
#' @seealso
#' The articles, which are vignettes of the package:
#'
#' * `vignette("paintr", package = "paintr")` is the place to start. It shows how to read a
#'   picture.
#' * `vignette("highlighting", package = "paintr")` shows how to fill cells with a colour.
#' * `vignette("base-vs-ggplot2", package = "paintr")` compares the two kinds of function.
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
## usethis namespace: end
NULL
