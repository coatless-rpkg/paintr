# Several pictures on a page.
#
# A painter is a plot like any other: it takes the next panel, and the plot that follows
# takes the one after that. What `plot()` does is the standard, so most of these tests draw
# the same page twice, with `plot()` and with painters, and compare.
#
# `par()` belongs to the device, so everything is asked while the device is open.

null_device <- function(env = parent.frame()) {
  grDevices::pdf(NULL, width = 7, height = 7)
  dev <- grDevices::dev.cur()
  withr::defer(grDevices::dev.off(dev), envir = env)
}

small <- matrix(1:6, nrow = 2)
paint <- function() paint_matrix(small)
other <- function() plot(1)

# The ways to put several plots on a page. The last one has panels of different sizes.
pages <- list(
  `one panel` = function() NULL,
  mfrow = function() graphics::par(mfrow = c(2, 2)),
  mfcol = function() graphics::par(mfcol = c(2, 2)),
  layout = function() {
    graphics::layout(matrix(c(1, 1, 2, 3), 2, byrow = TRUE), widths = c(1, 2))
  }
)

# Where each plot landed: its panel, its place on the page, and whether the page is full.
places <- function(set_up, draws) {
  null_device()
  set_up()
  lapply(draws, function(draw) {
    draw()
    graphics::par("mfg", "fig", "page", "new")
  })
}

test_that("painters take the panels of a page in turn, as plot() does", {
  for (nm in names(pages)) {
    # Five plots, so that every page runs over into a second one.
    expected <- places(pages[[nm]], rep(list(other), 5))
    expect_equal(places(pages[[nm]], rep(list(paint), 5)), expected, info = nm)
    # And in turn with plots that paintr did not draw.
    mixed <- list(other, paint, other, paint, other)
    expect_equal(places(pages[[nm]], mixed), expected, info = nm)
  }
})

test_that("every painter leaves the page to the plot that follows", {
  painters <- list(
    vector = function() paint_vector(1:3),
    matrix = function() paint_matrix(small),
    data_frame = function() paint_data_frame(data.frame(a = 1:2, b = 3:4)),
    list = function() paint_list(list(a = 1:3, b = 4)),
    array = function() paint_array(array(1:8, dim = c(2, 2, 2)))
  )
  expected <- places(pages$mfrow, rep(list(other), 5))
  expect_equal(places(pages$mfrow, unname(painters)), expected)
})

test_that("four pictures fill one page of a file, not four", {
  dir <- withr::local_tempdir()
  grDevices::pdf(file.path(dir, "page%d.pdf"), onefile = FALSE)
  graphics::par(mfrow = c(2, 2))
  for (i in 1:4) paint()
  grDevices::dev.off()
  expect_identical(list.files(dir), "page1.pdf")
})

test_that("the plot after a picture has the margins that the caller asked for", {
  # The panels have different sizes. What the caller set in lines or in inches has the same
  # size in both, and what they set as a share of the panel has not. And `cex` changes the
  # height of a line, but only from the next plot on.
  callers <- list(
    default = list(),
    lines = list(mar = c(2, 3, 1, 0)),
    `lines, then cex` = list(mar = c(2, 3, 1, 0), cex = 0.7),
    inches = list(mai = c(0.2, 1, 0.4, 0)),
    `inches, then cex` = list(mai = c(0.2, 1, 0.4, 0), cex = 0.7),
    `cex and mex` = list(mex = 0.5, cex = 1.2),
    # R makes the plot region square when the next plot starts, not when it is asked to.
    square = list(mar = c(2, 6, 1, 1), pty = "s"),
    region = list(plt = c(0.1, 0.9, 0.3, 0.8)),
    `region in the middle` = list(pty = "s", plt = c(0.1, 0.9, 0.2, 0.8)),
    # `pty` takes back the region that was set before it.
    `region, then pty` = list(pin = c(1, 2), pty = "m"),
    `outer margins` = list(oma = c(1, 2, 1, 2), mar = c(2, 2, 2, 2), cex = 0.7),
    `outer margins, region in inches` = list(oma = c(1, 2, 1, 2), pin = c(1, 2)),
    `outer margins, region` = list(oma = c(1, 2, 1, 2), plt = c(0.1, 0.9, 0.3, 0.8), cex = 0.7)
  )
  after <- function(draw, settings) {
    null_device()
    graphics::layout(matrix(1:3, 1), widths = c(1, 3, 2))
    graphics::par(settings)
    draw()
    other()
    graphics::par("mai", "mar", "mex", "cex", "pin", "plt", "pty")
  }
  for (nm in names(callers)) {
    expect_equal(after(paint, callers[[nm]]), after(other, callers[[nm]]), info = nm)
  }
})

test_that("margins that leave no room for a square do not stop the picture", {
  null_device()
  graphics::par(mai = c(1, 1, 8, 1), pty = "s")
  expect_no_error(paint())
  expect_equal(graphics::par("mai"), c(1, 1, 8, 1))
})

test_that("a plot region that the caller set by hand comes back, whichever way it was set", {
  regions <- list(
    pin = list(pin = c(3, 2)),
    plt = list(plt = c(0.2, 0.7, 0.3, 0.9)),
    # As large as the margins would make it, but in another place
    moved = list(mai = c(1, 1, 1, 1), plt = c(0, 5, 0, 5) / 7),
    # `par()` takes a region that is the wrong way round, and one that does not fit
    reversed = list(plt = c(0.9, 0.2, 0.3, 0.9)),
    `too large` = list(pin = c(9, 2)),
    `inside outer margins` = list(oma = c(1, 2, 1, 2), pin = c(3, 2)),
    `too large for a square` = list(pty = "s", pin = c(9, 2)),
    square = list(pty = "s", mar = c(2, 6, 1, 1))
  )
  for (nm in names(regions)) {
    null_device()
    graphics::par(regions[[nm]])
    before <- graphics::par(no.readonly = TRUE)
    suppressWarnings(paint())
    expect_equal(graphics::par(no.readonly = TRUE), before, info = nm)
  }
})

test_that("a picture uses up `par(new = TRUE)`, as plot() does", {
  # `new = TRUE` draws on top of what is there, once.
  null_device()
  other()
  graphics::par(new = TRUE)
  paint()
  expect_false(graphics::par("new"))
  expect_true(graphics::par("page"))
})

test_that("a small panel beside a large one does not stop the picture", {
  # The size of the next panel is not known until it is opened. The panel before it says
  # nothing: here it is a strip for a heading, much too low for a picture.
  null_device()
  graphics::layout(matrix(1:2, 2), heights = c(1, 40))
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  expect_no_error(paint())
  expect_equal(graphics::par("mfg"), c(2, 1, 2, 1))

  # And a panel that is too small is refused, with the caller's settings put back.
  null_device()
  graphics::layout(matrix(1:2, 2), heights = c(40, 1))
  graphics::par(mar = c(0, 0, 0, 0))
  other()
  before <- graphics::par(no.readonly = TRUE)
  expect_error(paint(), "device is too small to draw on")
  expect_equal(graphics::par(no.readonly = TRUE), before)
})

test_that("the text around a picture stays in the picture's own panel", {
  skip_if_not(can_read_bmp())
  # The left half holds the picture and the right half an empty plot. The text over and
  # under the picture is much wider than half a page. On the wide page it fits when it is
  # drawn smaller, and on the narrow one its end has to be cut off.
  for (width in c(6, 3)) {
    path <- withr::local_tempfile(fileext = ".bmp")
    grDevices::bmp(path, width = width, height = 2, units = "in", res = 100)
    graphics::par(mfrow = c(1, 2))
    paint_matrix(matrix(1:300, 100), max_rows = 3)
    graphics::plot.new()
    grDevices::dev.off()

    ink <- which(read_bmp(path)[, , 1L] < 200, arr.ind = TRUE)
    expect_gt(nrow(ink), 0)
    expect_lte(max(ink[, "col"]), 100 * width / 2)
  }
})

test_that("a plot that did not fit does not stop the picture that follows", {
  # The region is wider than the first panel, which is where R gives up. What `par()` says
  # about the layout is out of date then.
  null_device()
  graphics::layout(matrix(1:4, 2), widths = c(1, 4))
  graphics::par(pin = c(5, 2))
  expect_error(other())
  expect_no_error(paint())
  expect_equal(graphics::par("mfg"), c(1, 1, 2, 2))
})

test_that("a page of pictures survives being drawn again, as knitr does it", {
  draw_page <- function() {
    graphics::par(mfrow = c(1, 2))
    paint_matrix(small, highlight_rows = 1)
    paint_matrix(small, highlight_columns = 2:3)
  }
  null_device()
  grDevices::dev.control(displaylist = "enable")
  draw_page()
  recorded <- grDevices::recordPlot()

  # What a file holds, without the time at which it was made.
  dir <- withr::local_tempdir()
  contents <- function(name, draw) {
    grDevices::pdf(file.path(dir, paste0(name, "%d.pdf")), onefile = FALSE, compress = FALSE)
    draw()
    grDevices::dev.off()
    files <- list.files(dir, name, full.names = TRUE)
    expect_length(files, 1L)
    lines <- readLines(files[[1L]], warn = FALSE)
    lines[!grepl("Date", lines, useBytes = TRUE)]
  }
  expect_identical(
    contents("again", function() grDevices::replayPlot(recorded)),
    contents("fresh", draw_page)
  )
})

test_that("logarithmic axes are still logarithmic after a picture", {
  null_device()
  graphics::par(mfrow = c(1, 2))
  plot(1:10, log = "xy")
  before <- graphics::par("xlog", "ylog", "usr", "xaxp", "yaxp")
  paint()
  expect_equal(graphics::par("xlog", "ylog", "usr", "xaxp", "yaxp"), before)
})
