# Reading pixels back, for the tests that check a drawing rather than a table.
#
# `bmp()` writes an uncompressed raster, so `readBin()` is the whole decoder: no
# image package to suggest, and it works where `dev.capture()` does not.

#' Read a BMP as a height x width x 3 integer array of red, green and blue
#'
#' Rows count from the top. Understands 24 and 32 bit files and the 8 bit palette
#' files that cairo writes for a picture with few colours. Returns `NULL` for any
#' other depth, so that a caller can skip.
read_bmp <- function(path) {
  r <- readBin(path, "raw", file.size(path))
  int <- function(at, size = 4L) {
    readBin(r[at + seq_len(size)], "integer", 1L, size = size, endian = "little")
  }
  offset <- int(10L)
  width <- int(18L)
  height <- int(22L)
  bpp <- int(28L, 2L)
  if (!bpp %in% c(8L, 24L, 32L)) {
    return(NULL)
  }

  # A negative height means the rows are stored from the top down.
  n_row <- abs(height)
  stride <- ((bpp * width + 31L) %/% 32L) * 4L
  body <- matrix(as.integer(r[offset + seq_len(stride * n_row)]), nrow = stride)
  if (height > 0L) {
    body <- body[, rev(seq_len(n_row)), drop = FALSE]
  }

  # Colours are stored blue, green, red. A palette file stores an index into a
  # table of them instead, one four byte entry per colour, right after the header.
  channel <- if (bpp == 8L) {
    entries <- matrix(as.integer(r[55:offset]), nrow = 4L)
    index <- body[seq_len(width), , drop = FALSE] + 1L
    function(k) entries[4L - k, ][index]
  } else {
    first <- (seq_len(width) - 1L) * (bpp %/% 8L)
    function(k) body[first + 4L - k, , drop = FALSE]
  }
  aperm(array(unlist(lapply(1:3, channel)), c(width, n_row, 3L)), c(2L, 1L, 3L))
}

#' Can this machine write a BMP that `read_bmp()` reads back correctly?
can_read_bmp <- function() {
  path <- tempfile(fileext = ".bmp")
  on.exit(unlink(path), add = TRUE)
  drawn <- tryCatch({
    grDevices::bmp(path, width = 100, height = 100, bg = "white")
    # The default margins do not fit on a page this small.
    graphics::par(mai = c(0, 0, 0, 0))
    graphics::plot.new()
    graphics::rect(0.2, 0.2, 0.8, 0.8, col = "red", border = NA)
    grDevices::dev.off()
    TRUE
  }, error = function(e) FALSE)
  if (!drawn || !file.exists(path)) {
    return(FALSE)
  }
  px <- read_bmp(path)
  !is.null(px) && identical(px[50L, 50L, ], c(255L, 0L, 0L))
}
