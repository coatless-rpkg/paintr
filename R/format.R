# Turning values into text.
#
# `paint_format()` is called once for each formatting unit: the values that are written in
# the same way. That is a whole matrix, vector or array, one column of a data frame, or one
# element of a list. Nothing after this step looks at the type of a value again.

# Digits ------------------------------------------------------------------------

#' How many digits a number has before the decimal point
#'
#' @param x A double vector.
#'
#' @return An integer vector. Zero has one digit, and so has everything that is not finite.
#'
#' @keywords internal
#' @noRd
lhs_digits <- function(x) {
  out <- rep(1L, length(x))
  counted <- is.finite(x) & x != 0
  if (any(counted)) {
    size <- abs(x[counted])
    power <- floor(log10(size))
    # `log10()` can land on the wrong side of a power of ten.
    power <- power + (size >= 10^(power + 1)) - (size < 10^power)
    out[counted] <- as.integer(power) + 1L
  }
  out
}

#' How many significant digits it takes to write a number
#'
#' Up to `digits`, the precision of a double, so that rounding noise does not count:
#' `0.1 + 0.2` takes one digit and not seventeen.
#'
#' @param x A double vector of finite values.
#' @param digits The most there can be.
#'
#' @return An integer vector.
#'
#' @keywords internal
#' @noRd
sig_digits_needed <- function(x, digits = 15L) {
  out <- rep(as.integer(digits), length(x))
  exact <- signif(x, digits)
  open <- seq_along(x)
  for (s in seq_len(digits)) {
    if (length(open) == 0L) {
      break
    }
    enough <- signif(x[open], s) == exact[open]
    out[open[enough]] <- s
    open <- open[!enough]
  }
  out
}

#' How many decimals it takes to write a number
#'
#' @param x A double vector.
#' @param max_dec The most there can be.
#'
#' @return An integer vector, `0` for what is not finite.
#'
#' @keywords internal
#' @noRd
decs_to_exact <- function(x, max_dec = 350L) {
  out <- integer(length(x))
  fin <- is.finite(x)
  if (any(fin)) {
    decimals <- sig_digits_needed(x[fin]) - lhs_digits(x[fin])
    out[fin] <- pmin(as.integer(max_dec), pmax(0L, decimals))
  }
  out
}

#' Write each number with its own number of decimals
#'
#' `formatC()` takes one number of decimals for a whole vector.
#'
#' @param x A double vector.
#' @param d How many decimals each value gets.
#'
#' @return A character vector.
#'
#' @keywords internal
#' @noRd
formatC_each <- function(x, d) {
  out <- character(length(x))
  for (decimals in unique(d)) {
    here <- d == decimals
    out[here] <- formatC(x[here], format = "f", digits = decimals)
  }
  out
}

# Splitting -----------------------------------------------------------------------

#' Split a number after its last significant digit
#'
#' Digits count from the first one that is not a zero, so `0.0999` has three. After that
#' they all count, and `10000000000` is split into `100` and `00000000`.
#'
#' It must not be used on scientific notation. `1.00e+15` would lose its exponent.
#'
#' @param tok A character vector.
#' @param sigfig How many digits are significant.
#'
#' @return A list of two character vectors. `sig` is the part up to that digit and `insig`
#'   the rest, which is `""` for a string with fewer digits or none.
#'
#' @keywords internal
#' @noRd
split_sig <- function(tok, sigfig = 3L) {
  enough <- paste0("^([^1-9]*[1-9]([^0-9]*[0-9]){", as.integer(sigfig) - 1L, "}).*$")
  sig <- sub(enough, "\\1", tok)
  list(sig = sig, insig = substring(tok, nchar(sig) + 1L))
}

#' Split a number at its decimal point
#'
#' Numbers in one column are lined up on this place.
#'
#' @param tok A character vector.
#'
#' @return A list of two character vectors, `head` and `tail`. The point belongs to `tail`.
#'
#' @keywords internal
#' @noRd
split_dec <- function(tok) {
  head <- sub("\\..*$", "", tok)
  list(head = head, tail = substring(tok, nchar(head) + 1L))
}

#' Shorten strings, and make each one a single line
#'
#' Every name and every value that comes from the user goes through here. A line break, a
#' tab or another control character becomes a space. Drawn as it is, a line break would put
#' the second line into the cell below.
#'
#' @param x A character vector.
#' @param max_chars Longest string to allow, in characters.
#' @param ellipsis What to put at the end of a string that is cut off. It counts towards
#'   `max_chars`.
#' @param arg What the caller knows `max_chars` as, for the error message.
#'
#' @return A character vector. `NA` stays `NA`.
#'
#' @keywords internal
#' @noRd
truncate_chr <- function(x, max_chars = 12L, ellipsis = "...", arg = "max_chars") {
  if (length(x) == 0L) {
    return(character(0))
  }
  x <- gsub("[[:cntrl:]]", " ", x)
  cut <- nchar(ellipsis, type = "chars")
  if (!is_number(max_chars) || max_chars < cut + 1L) {
    stop(
      "`", arg, "` must be a single number of at least ", cut + 1L, ", because the \"",
      ellipsis, "\" at the end of a shortened string takes ", cut, ".",
      call. = FALSE
    )
  }
  long <- !is.na(x) & nchar(x, type = "chars") > max_chars
  if (any(long)) {
    x[long] <- paste0(substr(x[long], 1L, max_chars - cut), ellipsis)
  }
  x
}

# Naming a type -------------------------------------------------------------------

#' The short name of a type, such as `<dbl>`
#'
#' @param x Any R object.
#'
#' @return A string.
#'
#' @keywords internal
#' @noRd
type_tag <- function(x) {
  if (is.data.frame(x)) {
    return("<df>")
  }
  if (is.factor(x)) {
    return("<fct>")
  }
  # Both ways to store a date with a time. A `POSIXlt` is a list underneath, so it has to
  # come before the lists.
  if (inherits(x, c("POSIXct", "POSIXlt"))) {
    return("<dttm>")
  }
  if (inherits(x, "Date")) {
    return("<date>")
  }
  if (inherits(x, "difftime")) {
    return("<drtn>")
  }
  if (is.list(x)) {
    return("<list>")
  }
  switch(
    typeof(x),
    double = "<dbl>",
    integer = "<int>",
    character = "<chr>",
    logical = "<lgl>",
    complex = "<cpl>",
    paste0("<", class(x)[1], ">")
  )
}

#' The type and the size of an element of a list, such as `<int [3]>`
#'
#' Drawn in place of an element whose values are not drawn.
#'
#' @param x An element of a list.
#'
#' @return `elem_type()` gives the type alone, `<int>`. Both give `<NULL>` for `NULL`.
#'
#' @keywords internal
#' @noRd
elem_sum <- function(x) {
  if (is.null(x)) {
    return("<NULL>")
  }
  size <- if (is.null(dim(x))) length(x) else dim(x)
  sub(">$", paste0(" [", paste(size, collapse = " x "), "]>"), elem_type(x))
}

#' @rdname elem_sum
#' @keywords internal
#' @noRd
elem_type <- function(x) {
  if (is.null(x)) "<NULL>" else type_tag(x)
}

# Formatting ----------------------------------------------------------------------

#' Write values as text
#'
#' `paint_format()` turns the values of a structure into the text that the painters draw.
#' It is called for values that belong together: a whole matrix or vector, or one column of
#' a data frame. So the same value looks the same in every cell of a matrix.
#'
#' A number is written with `sigfig` significant digits, and with enough digits to have the
#' whole part in full. The ones after `sigfig` are drawn in grey. A number that is not
#' exact as it is written ends in a decimal point: `123456.789` becomes `123457.`
#'
#' All numbers of one call are written in the same notation. If the widest of them needs
#' more than `max_dec_width` characters, all of them are written in scientific notation.
#'
#' @param x A vector.
#' @param sigfig How many digits of a number are significant, from 1 to 15.
#' @param max_chars Longest string to draw in full, in characters. A longer one is cut off
#'   and ends in `ellipsis`.
#' @param max_dec_width Widest number to write without scientific notation, in characters.
#' @param subtle_digits Which digits to draw in grey. `"insignificant"` is every digit after
#'   `sigfig`, so `100000` has three grey zeros. `"rounded"` is the same, but only for numbers
#'   that are not exact as they are written. `"none"` is no digits at all.
#' @param ellipsis What to put at the end of a string that is cut off. Some devices, such as
#'   [grDevices::pdf()], cannot draw every character here.
#' @param ... Passed to methods.
#'
#' @return A data frame with one row for each value and these columns, all of them strings:
#'   \describe{
#'     \item{`sig`, `insig`}{The part in full ink and the grey part after it. Together they
#'       are the text.}
#'     \item{`head`, `tail`}{The same text, split at the decimal point.}
#'     \item{`ink`}{The colour: `"black"`, `"red"` for `NA`, `"blue"` for `Inf` and `NaN`, or
#'       `"grey50"` for the description of a list element.}
#'     \item{`align`}{`"decimal"`, `"left"` or `"right"`.}
#'   }
#'   The attribute `tag` is the short name of the type, such as `<dbl>`, and `sci` says
#'   whether the numbers are in scientific notation.
#'
#' @keywords internal
paint_format <- function(x,
                         sigfig = 3L,
                         max_chars = 12L,
                         max_dec_width = 13L,
                         subtle_digits = c("insignificant", "rounded", "none"),
                         ellipsis = "...",
                         ...) {
  UseMethod("paint_format")
}

#' Check the arguments that every method shares
#'
#' @inheritParams paint_format
#'
#' @return The choice of `subtle_digits`.
#'
#' @keywords internal
#' @noRd
check_format_args <- function(sigfig, max_chars, max_dec_width, subtle_digits) {
  if (!is_number(sigfig) || sigfig < 1L || sigfig > 15L) {
    stop("`sigfig` must be a single number between 1 and 15.", call. = FALSE)
  }
  if (!is_number(max_chars) || max_chars < 1L) {
    stop("`max_chars` must be a single positive number.", call. = FALSE)
  }
  if (!is_number(max_dec_width) || max_dec_width < 1L) {
    stop("`max_dec_width` must be a single positive number.", call. = FALSE)
  }
  match.arg(subtle_digits, c("insignificant", "rounded", "none"))
}

#' Put together what [paint_format()] returns
#'
#' `format_words()` is for text without digits to grey out or decimal points to line up.
#'
#' @param sig,insig,head,tail,ink,align Columns. `align` can be a single string.
#' @param tag,sci Attributes.
#' @param words The text, one string for each value.
#' @param na Which values are missing.
#'
#' @keywords internal
#' @noRd
format_frame <- function(sig, insig, head, tail, ink, align, tag, sci = FALSE) {
  out <- list2DF(list(
    sig = as.character(sig),
    insig = as.character(insig),
    head = as.character(head),
    tail = as.character(tail),
    ink = as.character(ink),
    align = rep_len(as.character(align), length(sig))
  ))
  attr(out, "tag") <- tag
  attr(out, "sci") <- sci
  out
}

#' @rdname format_frame
#' @keywords internal
#' @noRd
format_words <- function(words, na, align, tag) {
  words[na] <- "NA"
  blank <- character(length(words))
  format_frame(words, blank, words, blank, ifelse(na, "red", "black"), align, tag)
}

#' Write numbers
#'
#' @inheritParams paint_format
#' @param x A numeric vector.
#' @param tag The short name of the type.
#'
#' @return See [paint_format()].
#'
#' @keywords internal
#' @noRd
format_num <- function(x, sigfig, max_dec_width, subtle_digits, tag) {
  # `+ 0` turns a negative zero, which would be written as "-0", into a zero.
  x <- as.double(x) + 0
  fin <- is.finite(x)

  # Every value gets its own number of decimals: as many as `sigfig` asks for, and no more
  # than it has. With one number for all, `c(1, 1e10)` would be written as "1.00" and
  # "10000000000.00", which is wide enough for scientific notation.
  asked <- pmax(0L, as.integer(sigfig) - lhs_digits(x))
  has <- decs_to_exact(x)
  decimals <- pmin(asked, has)
  tok <- rep("NA", length(x))
  tok[fin] <- formatC_each(x[fin], decimals[fin])

  # The point at the end of a whole number that is not exact.
  rounded <- fin & decimals < has
  mark <- rounded & decimals == 0L
  tok[mark] <- paste0(tok[mark], ".")

  sci <- any(fin) && max(nchar(tok[fin])) > as.integer(max_dec_width)
  if (sci) {
    tok[fin] <- formatC(x[fin], format = "e", digits = as.integer(sigfig) - 1L)
  }
  tok[is.nan(x)] <- "NaN"
  tok[x %in% Inf] <- "Inf"
  tok[x %in% -Inf] <- "-Inf"

  # In scientific notation every digit is significant.
  greyed <- rep(!sci && subtle_digits != "none", length(x))
  if (subtle_digits == "rounded") {
    greyed <- greyed & rounded
  }
  part <- split_sig(tok, sigfig)
  point <- split_dec(tok)
  format_frame(
    sig = ifelse(greyed, part$sig, tok),
    insig = ifelse(greyed, part$insig, ""),
    head = point$head,
    tail = point$tail,
    ink = ifelse(fin, "black", ifelse(is.na(x) & !is.nan(x), "red", "blue")),
    align = "decimal",
    tag = tag,
    sci = sci
  )
}

#' @rdname paint_format
#' @export
paint_format.double <- function(x,
                                sigfig = 3L,
                                max_chars = 12L,
                                max_dec_width = 13L,
                                subtle_digits = c("insignificant", "rounded", "none"),
                                ellipsis = "...",
                                ...) {
  subtle_digits <- check_format_args(sigfig, max_chars, max_dec_width, subtle_digits)
  format_num(x, sigfig, max_dec_width, subtle_digits, "<dbl>")
}

#' @rdname paint_format
#' @export
paint_format.integer <- function(x,
                                 sigfig = 3L,
                                 max_chars = 12L,
                                 max_dec_width = 13L,
                                 subtle_digits = c("insignificant", "rounded", "none"),
                                 ellipsis = "...",
                                 ...) {
  subtle_digits <- check_format_args(sigfig, max_chars, max_dec_width, subtle_digits)
  format_num(x, sigfig, max_dec_width, subtle_digits, "<int>")
}

#' @rdname paint_format
#' @export
paint_format.character <- function(x,
                                   sigfig = 3L,
                                   max_chars = 12L,
                                   max_dec_width = 13L,
                                   subtle_digits = c("insignificant", "rounded", "none"),
                                   ellipsis = "...",
                                   ...) {
  check_format_args(sigfig, max_chars, max_dec_width, subtle_digits)
  format_words(truncate_chr(as.character(x), max_chars, ellipsis), is.na(x), "left", "<chr>")
}

#' @rdname paint_format
#' @export
paint_format.logical <- function(x,
                                 sigfig = 3L,
                                 max_chars = 12L,
                                 max_dec_width = 13L,
                                 subtle_digits = c("insignificant", "rounded", "none"),
                                 ellipsis = "...",
                                 ...) {
  check_format_args(sigfig, max_chars, max_dec_width, subtle_digits)
  format_words(as.character(x), is.na(x), "right", "<lgl>")
}

#' @rdname paint_format
#' @export
paint_format.factor <- function(x,
                                sigfig = 3L,
                                max_chars = 12L,
                                max_dec_width = 13L,
                                subtle_digits = c("insignificant", "rounded", "none"),
                                ellipsis = "...",
                                ...) {
  check_format_args(sigfig, max_chars, max_dec_width, subtle_digits)
  format_words(truncate_chr(as.character(x), max_chars, ellipsis), is.na(x), "left", "<fct>")
}

#' @rdname paint_format
#' @export
paint_format.list <- function(x,
                              sigfig = 3L,
                              max_chars = 12L,
                              max_dec_width = 13L,
                              subtle_digits = c("insignificant", "rounded", "none"),
                              ellipsis = "...",
                              ...) {
  check_format_args(sigfig, max_chars, max_dec_width, subtle_digits)
  # Never shortened, because half of "<dbl [2 x 2]>" says nothing. Grey, because it
  # describes the element and is not its value.
  tok <- vapply(x, elem_sum, character(1), USE.NAMES = FALSE)
  blank <- character(length(tok))
  format_frame(tok, blank, tok, blank, rep("grey50", length(tok)), "left", "<list>")
}

#' @rdname paint_format
#' @export
paint_format.default <- function(x,
                                 sigfig = 3L,
                                 max_chars = 12L,
                                 max_dec_width = 13L,
                                 subtle_digits = c("insignificant", "rounded", "none"),
                                 ellipsis = "...",
                                 ...) {
  check_format_args(sigfig, max_chars, max_dec_width, subtle_digits)
  # Dates, times, durations and complex numbers know how to write themselves. `format()`
  # pads them to one width.
  words <- trimws(format(x))
  format_words(truncate_chr(words, max_chars, ellipsis), is.na(x), "left", type_tag(x))
}
