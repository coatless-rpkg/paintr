# The pixel tests are only as good as the reader under them, so it is checked
# against files whose every pixel is known. `grDevices::bmp()` writes 24-bit
# files on some platforms and 8-bit palette files on others (cairo, for a picture
# with few colours), and a reader that knew only one of them would skip every
# pixel test on the rest.

# A 2 x 2 BMP, written by hand: red, white over black, blue.
write_bmp <- function(path, bpp, top_down = FALSE) {
  int <- function(x, size) writeBin(as.integer(x), raw(), size = size, endian = "little")
  px <- list(c(255L, 0L, 0L), c(255L, 255L, 255L), c(0L, 0L, 0L), c(0L, 0L, 255L))
  rows <- if (top_down) list(1:2, 3:4) else list(3:4, 1:2)
  pal <- raw()
  body <- if (bpp == 8L) {
    pal <- do.call(c, lapply(px, function(p) as.raw(c(rev(p), 0L))))
    do.call(c, lapply(rows, function(r) as.raw(c(r - 1L, 0L, 0L))))
  } else {
    pad <- if (bpp == 24L) 2L else 0L
    alpha <- if (bpp == 32L) 255L else NULL
    do.call(c, lapply(rows, function(r) {
      as.raw(c(unlist(lapply(px[r], function(p) c(rev(p), alpha))), rep(0L, pad)))
    }))
  }
  off <- 54L + length(pal)
  writeBin(c(
    charToRaw("BM"), int(off + length(body), 4), int(0, 4), int(off, 4),
    int(40, 4), int(2, 4), int(if (top_down) -2 else 2, 4), int(1, 2), int(bpp, 2),
    int(0, 4), int(length(body), 4), int(0, 4), int(0, 4),
    int(if (bpp == 8L) 4 else 0, 4), int(0, 4), pal, body
  ), path)
}

test_that("read_bmp() reads 8, 24 and 32 bit files, stored either way up", {
  want <- array(0L, c(2L, 2L, 3L))
  want[1, 1, ] <- c(255L, 0L, 0L)
  want[1, 2, ] <- c(255L, 255L, 255L)
  want[2, 1, ] <- c(0L, 0L, 0L)
  want[2, 2, ] <- c(0L, 0L, 255L)

  for (bpp in c(8L, 24L, 32L)) {
    for (top_down in c(FALSE, TRUE)) {
      f <- withr::local_tempfile(fileext = ".bmp")
      write_bmp(f, bpp, top_down)
      expect_identical(read_bmp(f), want, info = paste(bpp, "bit, top down:", top_down))
    }
  }
})

test_that("read_bmp() reads what this machine's bmp() writes", {
  f <- withr::local_tempfile(fileext = ".bmp")
  opened <- tryCatch({
    grDevices::bmp(f, width = 40, height = 20, bg = "white")
    graphics::par(mai = c(0, 0, 0, 0))
    graphics::plot.new()
    graphics::plot.window(c(0, 1), c(0, 1), xaxs = "i", yaxs = "i")
    graphics::rect(0, 0.5, 0.5, 1, col = "red", border = NA)
    grDevices::dev.off()
    TRUE
  }, error = function(e) FALSE)
  skip_if_not(opened && file.exists(f), "no bmp device")

  px <- read_bmp(f)
  expect_identical(dim(px), c(20L, 40L, 3L))
  expect_identical(px[3, 5, ], c(255L, 0L, 0L))
  expect_identical(px[17, 35, ], c(255L, 255L, 255L))
})

test_that("read_bmp() returns NULL for a depth it does not know", {
  f <- withr::local_tempfile(fileext = ".bmp")
  write_bmp(f, 24L)
  r <- readBin(f, "raw", file.size(f))
  r[29:30] <- as.raw(c(16L, 0L))
  writeBin(r, f)
  expect_null(read_bmp(f))
})
