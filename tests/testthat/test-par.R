# Drawing with base graphics, checked on an open device.
#
# `par()` belongs to the device. Closing the device resets it and destroys the evidence, so
# everything here is asked while the device is still open. A test that draws, closes the
# device and then compares `par()` passes whatever the painter did to it.
#
# `test-pages.R` has the tests of several pictures on one page.

local_null_pdf <- function(..., env = parent.frame()) {
  grDevices::pdf(NULL, ...)
  dev <- grDevices::dev.cur()
  withr::defer(grDevices::dev.off(dev), envir = env)
  invisible(dev)
}

# The cell table, its column widths and its drawn height -- everything
# `render_base()` needs.
fx <- function(x, ...) {
  cells <- paint_cells(x, ...)
  list(
    cells = cells,
    col_w = column_widths(cells),
    n_row = attr(cells, "n_row"),
    note = attr(cells, "note")
  )
}

draw <- function(f, ...) {
  render_base(f$cells, f$col_w, f$n_row, ...)
}

# The three structures, as the three base painters would hand them over.
fixtures <- function() {
  list(
    matrix = fx(matrix(c(10, 200, -30, 40, 500, 30, 90, -55, 10), ncol = 3),
                show_indices = "all"),
    vector = fx(letters[1:6], show_indices = "outside"),
    data_frame = fx(data.frame(
      n = c(1.5, 123456.789), s = c("ab", "cdef"), l = c(TRUE, NA),
      stringsAsFactors = FALSE
    ))
  )
}

# The caller's settings come back -----------------------------------------------

test_that("render_base() restores par() exactly -- measured on a LIVE device", {
  for (nm in names(fixtures())) {
    f <- fixtures()[[nm]]
    local_null_pdf()

    before <- graphics::par(no.readonly = TRUE)
    draw(f, graph_title = "Data Object: x", graph_subtitle = "3 rows x 3 columns")
    after <- graphics::par(no.readonly = TRUE)

    # Compared with the device still open. `expect_equal()`, not
    # `expect_identical()`: restoring `usr` through `par()` round-trips at
    # double precision and can move the last bit.
    expect_equal(after, before, info = nm)
  }
})

test_that("par() survives a user's own non-default settings", {
  local_null_pdf()
  # A caller who has already customised their device. We must give back THEIR
  # values, not the defaults.
  #
  # `cex`, `mex` and `col` matter most here. The usual `par(op)` loses all three: it sets
  # `mfrow`, which resets `cex` and `mex`, and `fg`, which resets `col`. The others show
  # that the painter leaves alone what it has no need to change.
  graphics::par(
    mar = c(3, 4, 5, 6), cex = 1.3, ps = 9, bg = "ivory", pty = "s",
    col = "red", lwd = 2, lty = 3, pch = 17, mex = 1.5
  )
  before <- graphics::par(no.readonly = TRUE)

  draw(fixtures()$matrix, graph_title = "t")

  after <- graphics::par(no.readonly = TRUE)
  expect_equal(after, before)
  expect_equal(graphics::par("mar"), c(3, 4, 5, 6))
  expect_equal(graphics::par("cex"), 1.3)
  expect_equal(graphics::par("ps"), 9)
  expect_equal(graphics::par("bg"), "ivory")
  expect_equal(graphics::par("pty"), "s")
  expect_equal(graphics::par("col"), "red")
  expect_equal(graphics::par("lwd"), 2)
  # `par()` normalises the line type to its name, so 3 comes back as "dotted".
  expect_equal(graphics::par("lty"), "dotted")
  expect_equal(graphics::par("pch"), 17)
  # `mai` is `mar * csi * mex`, so a wrong `mex` makes the margins wrong as well.
  expect_equal(graphics::par("mex"), 1.5)
})

# `csi`, the height of a margin line in inches, is the hidden part of `mai = mar * csi *
# mex`. It follows from `cex`, but only when something in the layout changes, and it cannot
# be set. So the order in which the caller set `cex`, `mex` and `mar` is part of their
# settings, and the fixtures below set them in different orders.

test_that("render_base() restores mai for a caller whose mar was set after their cex", {
  local_null_pdf()
  graphics::par(col = "red", cex = 1.3)
  graphics::par(mar = c(3, 4, 5, 6)) # after `cex`, so that `mai` depends on it
  before <- graphics::par(no.readonly = TRUE)

  draw(fixtures()$matrix, graph_title = "t", note = "# 1 more row")

  expect_equal(graphics::par(no.readonly = TRUE), before)
  expect_equal(graphics::par("mai"), before$mai)
  expect_equal(graphics::par("mar"), c(3, 4, 5, 6))
  expect_equal(graphics::par("col"), "red")
  expect_equal(graphics::par("cex"), 1.3)
})

test_that("render_base() restores oma/omi, pin/plt and a caller's explicit pin", {
  local_null_pdf()
  graphics::par(col = "red", cex = 1.3, oma = c(1, 2, 3, 4))
  before <- graphics::par(no.readonly = TRUE)
  draw(fixtures()$matrix, graph_title = "t")
  expect_equal(graphics::par(no.readonly = TRUE), before)
  expect_equal(graphics::par("oma"), c(1, 2, 3, 4))

  # A region that was set by hand does not follow from the margins, so putting the margins
  # back is not enough.
  local_null_pdf()
  graphics::par(col = "red", cex = 1.3, pin = c(3, 2))
  before <- graphics::par(no.readonly = TRUE)
  draw(fixtures()$matrix, graph_title = "t")
  expect_equal(graphics::par(no.readonly = TRUE), before)
  expect_equal(graphics::par("pin"), c(3, 2))
})

# What the next plot depends on: everything but the panel that was drawn in.
settings <- function() {
  op <- graphics::par(no.readonly = TRUE)
  op[setdiff(names(op), c("mfg", "fig"))]
}

test_that("a caller half way through a page gets the next panel, and their settings back", {
  local_null_pdf()
  graphics::par(mfrow = c(2, 2))
  plot(1:10) # the first panel is theirs
  graphics::par(col = "red", cex = 1.3)
  before <- settings()

  draw(fixtures()$matrix, graph_title = "t")

  expect_equal(settings(), before)
  # The picture is in the second panel, and the next plot starts a third.
  expect_equal(graphics::par("mfg"), c(1, 2, 2, 2))
  expect_false(graphics::par("new"))
})

test_that("render_base() restores mex, and does not rescale mar behind the caller's back", {
  # With `mex` lost and `mai` kept, `mar` comes back twice as large. The next plot still
  # looks right, but every later `par(mar = )` and `mtext(line = )` is at half the size.
  local_null_pdf(width = 7, height = 5)
  graphics::par(mex = 2)
  before <- graphics::par(no.readonly = TRUE)
  expect_equal(before$mar, c(5.1, 4.1, 4.1, 2.1)) # or the assertion below is empty

  draw(fixtures()$matrix, graph_title = "t")

  expect_equal(graphics::par("mex"), 2)
  expect_equal(graphics::par("mar"), c(5.1, 4.1, 4.1, 2.1))
  expect_equal(graphics::par("mai"), before$mai)
  expect_equal(graphics::par(no.readonly = TRUE), before)
})

test_that("mex survives whichever order the caller set it in, with cex and mar", {
  # `csi` is path-dependent, so the ORDER the caller wrote is part of the state.
  # `cex` BEFORE `mar` is the ordering that hid the original `mai` leak; add `mex`
  # to it and it is the ordering that hides this one.
  orders <- list(
    cex_then_mar = function() {
      graphics::par(col = "red", cex = 1.3, mex = 1.5)
      graphics::par(mar = c(3, 4, 5, 6))
    },
    mar_then_cex = function() {
      graphics::par(mar = c(3, 4, 5, 6))
      graphics::par(col = "red", cex = 1.3, mex = 1.5)
    },
    mex_last = function() {
      graphics::par(col = "red", cex = 1.3)
      graphics::par(mar = c(3, 4, 5, 6))
      graphics::par(mex = 1.5)
    }
  )
  for (nm in names(orders)) {
    local_null_pdf(width = 7, height = 5)
    orders[[nm]]()
    before <- graphics::par(no.readonly = TRUE)
    csi_before <- graphics::par("csi")

    draw(fixtures()$matrix, graph_title = "t", note = "# 1 more row")

    expect_equal(graphics::par(no.readonly = TRUE), before, info = nm)
    expect_equal(graphics::par("mex"), 1.5, info = nm)
    expect_equal(graphics::par("mar"), c(3, 4, 5, 6), info = nm)
    expect_equal(graphics::par("mai"), before$mai, info = nm)
    expect_equal(graphics::par("cex"), 1.3, info = nm)
    expect_equal(graphics::par("col"), "red", info = nm)
    # `csi` is read-only, so it is not in `before` -- and it is the hidden state
    # that makes `mar` and `mai` agree. Check it by hand.
    expect_equal(graphics::par("csi"), csi_before, info = nm)
    expect_equal(
      graphics::par("mai"),
      graphics::par("mar") * graphics::par("csi") * graphics::par("mex"),
      info = nm
    )
  }
})

test_that("the margins come back on a page of 2 by 2, where R makes the text smaller", {
  # `par(mfrow = c(2, 2))` sets `cex` to 0.83. When `cex` changes after that, a line of text
  # has the height that belongs to 0.83 and not to the current `cex`. So `mex`, which makes R
  # work that height out anew, cannot be put back last.
  for (grid in list(c(2, 2), c(3, 3))) {
    local_null_pdf(width = 10, height = 8)
    graphics::par(mfrow = grid)
    plot(1:10) # the first panel is theirs
    graphics::par(col = "red", cex = 1.3, mex = 1.5, mar = c(2, 2, 2, 2))
    before <- settings()
    csi_before <- graphics::par("csi")

    draw(fixtures()$matrix, graph_title = "t")

    info <- paste0(grid[[1L]], "x", grid[[2L]])
    expect_equal(settings(), before, info = info)
    expect_equal(graphics::par("csi"), csi_before, info = info)
    expect_equal(graphics::par("mar"), before$mar, info = info)
    expect_equal(graphics::par("mex"), 1.5, info = info)
    expect_equal(graphics::par("cex"), 1.3, info = info)
    expect_equal(graphics::par("mfg"), c(1, 2, grid), info = info)
  }
})

# ---------------------------------------------------------------------------
# csi's laziness bites on the way IN as well: the note band
# ---------------------------------------------------------------------------

test_that("the note band is reserved with the csi the draw USES, not the caller's", {
  # `render_base()` pins `cex = 1`, so the margin line `mtext()` finally draws on
  # is the `cex = 1` csi. But `par("csi")` read straight after `par(cex = 1)` is
  # STALE -- csi is lazy, and it still holds the CALLER's value. A caller who has
  # already drawn at `cex = 0.5` therefore hands over `csi = 0.1` while the draw
  # happens at `csi = 0.2`, `base_mai()` under-reserves the bottom band by exactly
  # that gap, and the device edge bisects the "# N more rows" note -- the very
  # clipping the band exists to prevent.
  local_null_pdf(width = 7, height = 5)
  graphics::par(cex = 0.5)
  plot(1:10) # what makes the caller's csi live, and small
  csi_caller <- graphics::par("csi")

  f <- fx(matrix(1:600, nrow = 30, ncol = 20))
  expect_true(has_text(f$note)) # or this test is vacuous
  r <- suppressWarnings(draw(f, note = f$note))

  # Measure the csi the draw really ran at, the way render_base() does.
  graphics::par(cex = 1)
  graphics::par(mar = graphics::par("mar"))
  csi_draw <- graphics::par("csi")
  expect_gt(csi_draw, csi_caller) # non-vacuous: the caller's value IS smaller

  # The panel we got back is the one the correct band implies.
  din <- grDevices::dev.size("in")
  mai_used <- base_mai(NULL, NULL, f$note, csi = csi_draw)
  expect_equal(r$pin[[2L]], din[[2L]] - mai_used[[1L]] - mai_used[[3L]])

  # And the caller's stale csi would have reserved a visibly smaller band.
  mai_stale <- base_mai(NULL, NULL, f$note, csi = csi_caller)
  expect_lt(mai_stale[[1L]], mai_used[[1L]])
})

test_that("the note is NOT bisected by the device edge when the caller has set mex", {
  # `base_mai()` reserves `note_line * csi` inches for the note. `draw_bands()` puts
  # it there with `mtext(line = note_line)`, and a margin line is `csi * mex` inches.
  # So the band we reserve and the band we draw into are the same band ONLY at
  # `mex == 1` -- which is why `render_base()` pins it. Without the pin, a caller at
  # `par(mex = 2)` gets the note drawn twice as far down as the space kept for it,
  # and the bottom of the device slices it in half.
  #
  # MEASURED, not eyeballed: svglite writes the note's baseline as an absolute `y`
  # in px from the top of the device, so the clipping is arithmetic.
  skip_if_not_installed("svglite")

  height_in <- 5
  height_px <- height_in * 72 # svglite's user unit is 1/72 in

  # `y` is the note's baseline, in px from the TOP of the device; `csi` is the
  # margin line the draw actually ran at.
  note_y <- function(mex) {
    svg <- withr::local_tempfile(fileext = ".svg")
    svglite::svglite(svg, width = 7, height = height_in)
    graphics::par(mex = mex)
    f <- fx(matrix(1:600, nrow = 30, ncol = 20))
    expect_true(has_text(f$note)) # or this test is vacuous
    suppressWarnings(draw(f, note = f$note))
    graphics::par(cex = 1, mex = 1) # the units the draw used
    csi <- graphics::par("csi")
    grDevices::dev.off()

    hit <- grep(f$note, readLines(svg, warn = FALSE), fixed = TRUE, value = TRUE)
    expect_length(hit, 1L) # the note reached the device exactly once
    list(
      y = as.numeric(sub(".*y='([0-9.]+)'.*", "\\1", hit)),
      band = base_mai(NULL, NULL, f$note, csi = csi)[[1L]] * 72 # reserved, in px
    )
  }

  plain <- note_y(1)
  doubled <- note_y(2)

  for (m in list(plain, doubled)) {
    # The baseline is ON the device -- it has not fallen off the bottom edge.
    expect_gt(height_px - m$y, 0)
    # ...and it is inside the band `base_mai()` kept for it. The band is a whole
    # `lead(note_pt)` deep, which is the note's ascent AND its descent, so a
    # baseline inside the band means the ink is inside the device. That is the
    # agreement between the two functions, and it is the thing that broke.
    expect_lt(height_px - m$y, m$band)
  }

  # And the invariant behind it: WHERE the note lands is a function of the DEVICE,
  # not of the caller's `par()`. Before the pin this failed by `note_line * csi *
  # (mex - 1) * 72` = 5.76px, which put the baseline at 361.76 on a 360px device --
  # below the bottom edge entirely, with the note sliced in half by it.
  expect_equal(doubled$y, plain$y)
  expect_equal(doubled$band, plain$band)
})

test_that("`new` does not leak when the device is too small to draw on", {
  # Nothing has been drawn on this device yet. Setting `mfg` there sets `new = TRUE`, and
  # `par(new = FALSE)` cannot take that back, so `mfg` must not be touched.
  local_null_pdf(width = 3, height = 0.5)
  graphics::par(mar = c(0, 0, 0, 0)) # so the CALLER's own par() is a valid one
  before <- graphics::par(no.readonly = TRUE)
  expect_false(before$new)

  f <- fx(matrix(1:4, 2))
  expect_error(
    draw(f, graph_title = "t", graph_subtitle = "s"),
    "too small"
  )

  expect_false(graphics::par("new"))
  expect_equal(graphics::par(no.readonly = TRUE), before)
})

test_that("a caller mid-mfrow whose device is too small keeps their panel too", {
  # No picture was drawn, so the pointer is still at the panel of the caller's last plot.
  local_null_pdf(width = 3, height = 1)
  graphics::par(mfrow = c(2, 2), mar = c(0, 0, 0, 0))
  plot(1:10)
  graphics::par(col = "red", cex = 1.3)
  before <- graphics::par(no.readonly = TRUE)

  f <- fx(matrix(1:4, 2))
  expect_error(draw(f, graph_title = "t", graph_subtitle = "s"), "too small")

  expect_equal(graphics::par(no.readonly = TRUE), before)
  expect_equal(graphics::par("mfg"), before$mfg)
  expect_equal(graphics::par("col"), "red")
  expect_false(graphics::par("new"))
})

test_that("comparing par() does notice a painter that leaves its margins behind", {
  local_null_pdf()
  before <- graphics::par(no.readonly = TRUE)

  unrestored <- function() {
    graphics::par(mar = c(0.1, 0.1, 2, 0.1))
    graphics::plot.new()
    graphics::plot.window(xlim = c(0, 4), ylim = c(0, 3))
    invisible(NULL)
  }
  unrestored()

  after <- graphics::par(no.readonly = TRUE)
  expect_false(isTRUE(all.equal(after, before)))
  # The next plot would get these margins.
  expect_equal(graphics::par("mar"), c(0.1, 0.1, 2, 0.1))
})

test_that("par() is restored even when render_base() errors", {
  local_null_pdf()
  before <- graphics::par(no.readonly = TRUE)
  f <- fixtures()$matrix

  # `paint_resolve()` rejects this -- and it is called AFTER par(mai =) and
  # plot.new(), so only `on.exit()` can save the caller.
  expect_error(draw(list(cells = f$cells, col_w = f$col_w[1:2], n_row = f$n_row)), "widths")
  expect_error(
    render_base(f$cells, f$col_w[1L], f$n_row),
    "widths"
  )
  expect_equal(graphics::par(no.readonly = TRUE), before)
})

test_that("a device too small for the CALLER's own margins does not error on restore", {
  # R's default margins alone leave no room on a device this small, so the caller's `pin` is
  # negative before the picture is drawn, and `par()` refuses to set it.
  for (side in c(1.8, 1.0)) {
    local_null_pdf(width = side, height = side)
    before <- graphics::par(no.readonly = TRUE)
    # Non-vacuous: the caller's own pin really is unrestorable on this device,
    # so a fix that merely avoided drawing small wouldn't pass this by
    # accident.
    expect_true(before$pin[[2L]] < 0, info = paste0(side, "in"))

    # `suppressWarnings()`: a fixture this small also trips the legibility
    # floor, which is a separate, expected warning -- not the thing under
    # test here.
    expect_no_error(suppressWarnings(draw(fixtures()$matrix)))

    expect_equal(graphics::par(no.readonly = TRUE), before, info = paste0(side, "in"))
  }
})

test_that("a device too NARROW for the caller's margins does not error on restore", {
  # The default margins want 1.24 inches at the sides, and the device is 0.4 inches wide. One
  # side of the plot region is then below zero.
  local_null_pdf(width = 0.4, height = 6)
  before <- graphics::par(no.readonly = TRUE)

  # The fixture is what it should be: `par()` refuses this region.
  expect_true(any(before$plt < 0))
  expect_error(graphics::par(plt = before$plt), "plt")

  expect_no_error(suppressWarnings(draw(fixtures()$matrix)))
  expect_equal(graphics::par(no.readonly = TRUE), before)
})

test_that("a caller with hostile margins does not error on restore", {
  # An ordinary device, and margins that are larger than it: 11.97 inches from top to bottom
  # on a device of 5.
  local_null_pdf(width = 7, height = 5)
  graphics::par(cex = 1.7, mar = c(9, 8, 7, 6), mex = 2.2)

  before <- graphics::par(no.readonly = TRUE)
  csi_before <- graphics::par("csi")

  expect_true(any(before$plt < 0))
  expect_error(graphics::par(plt = before$plt), "plt")

  expect_no_error(suppressWarnings(draw(fixtures()$matrix)))

  expect_equal(graphics::par(no.readonly = TRUE), before)
  expect_equal(graphics::par("csi"), csi_before)
  expect_equal(graphics::par("cex"), 1.7)
  expect_equal(graphics::par("mex"), 2.2)
  expect_equal(graphics::par("mar"), c(9, 8, 7, 6))
})

test_that("a device too small for the CALLER's own outer margins does not error on restore", {
  # The device is 0.4 inches wide, which is less than the caller's outer margins.
  local_null_pdf(width = 0.4, height = 6)
  graphics::par(oma = c(2, 2, 2, 2), cex = 0.8, mex = 1.3)
  before <- graphics::par(no.readonly = TRUE)

  # The fixture is what it should be: `par()` refuses this outer region.
  expect_true(any(before$omd < 0))
  expect_error(graphics::par(omd = before$omd), "omd")

  # `suppressWarnings()`: a fixture this small also trips the legibility floor,
  # which is a separate, expected warning -- not the thing under test here.
  expect_no_error(suppressWarnings(draw(fixtures()$matrix)))

  expect_equal(graphics::par(no.readonly = TRUE), before)
  expect_equal(graphics::par("oma"), c(2, 2, 2, 2))
  expect_equal(graphics::par("cex"), 0.8)
  expect_equal(graphics::par("mex"), 1.3)
})

# ---------------------------------------------------------------------------
# the bands are reserved in INCHES, not in `mar` lines
# ---------------------------------------------------------------------------

test_that("par('pin') IS the panel: device size minus the reserved bands", {
  local_null_pdf(width = 7, height = 5)
  f <- fixtures()$matrix
  r <- draw(f, graph_title = "t", graph_subtitle = "s", note = "# 1 more row")

  mai <- base_mai("t", "s", "# 1 more row")
  din <- grDevices::dev.size("in")
  expect_equal(r$pin[[1L]], din[[1L]] - mai[[2L]] - mai[[4L]])
  expect_equal(r$pin[[2L]], din[[2L]] - mai[[1L]] - mai[[3L]])
})

test_that("the band is the same size on any device pointsize -- mar would not be", {
  # This is the whole reason for `par(mai =)`. A margin given in LINES is a
  # multiple of par("csi"), which is a function of the device's pointsize, so
  # `par(mar = c(0.1, 0.1, 2, 0.1))` reserves a different band on
  # pdf(pointsize = 6) than on pdf(pointsize = 18) -- and par("pin") then stops
  # being the panel that panel_grid() reports.
  f <- fixtures()$matrix
  pins <- list()
  for (ps in c(6, 18)) {
    local_null_pdf(width = 7, height = 5, pointsize = ps)
    pins[[as.character(ps)]] <- draw(f, graph_title = "t", graph_subtitle = "s")$pin
    grDevices::dev.off()
  }
  expect_equal(pins[["6"]], pins[["18"]])

  # Non-vacuous: the `mar` route really does move with the pointsize.
  csi <- numeric(0)
  for (ps in c(6, 18)) {
    local_null_pdf(width = 7, height = 5, pointsize = ps)
    graphics::par(mar = c(0.1, 0.1, 2, 0.1))
    csi <- c(csi, graphics::par("pin")[[2L]])
    grDevices::dev.off()
  }
  expect_false(isTRUE(all.equal(csi[[1L]], csi[[2L]])))
})

# ---------------------------------------------------------------------------
# xaxs = "i" -- the silent killer
# ---------------------------------------------------------------------------

test_that("xaxs/yaxs = 'i': par('usr') IS the letterbox, with no 4% padding", {
  local_null_pdf(width = 7, height = 5)
  f <- fixtures()$matrix
  r <- draw(f)

  # `cell_geometry()` computed u/x0/y0 in inches from the panel. If `plot.window()`
  # honoured `xaxs = "i"` then par("usr") is exactly that letterbox expressed in
  # layout units. With the default "r" it is padded by 4% and every inch we
  # convert is wrong.
  expect_equal(r$usr[[1L]], -r$x0 / r$u)
  expect_equal(r$usr[[3L]], -r$y0 / r$u)
  expect_equal(r$usr[[2L]], (r$pin[[1L]] - r$x0) / r$u)
  expect_equal(r$usr[[4L]], (r$pin[[2L]] - r$y0) / r$u)

  # One user unit is one cell, on both axes: that is what `asp = 1` buys, and it
  # is the invariant everything downstream rests on.
  expect_equal((r$usr[[2L]] - r$usr[[1L]]) / r$pin[[1L]], 1 / r$u)
  expect_equal((r$usr[[4L]] - r$usr[[3L]]) / r$pin[[2L]], 1 / r$u)

  # The binding axis is filled exactly, edge to edge -- no padding anywhere.
  bind_x <- isTRUE(all.equal(c(r$usr[[1L]], r$usr[[2L]]), c(0, sum(f$col_w))))
  bind_y <- isTRUE(all.equal(c(r$usr[[3L]], r$usr[[4L]]), c(0, f$n_row)))
  expect_true(bind_x || bind_y)
})

test_that("the xaxs assertion is NOT vacuous: the default 'r' pads by 4% a side", {
  local_null_pdf(width = 7, height = 5)
  f <- fixtures()$matrix
  r <- draw(f)

  # Rebuild render_base()'s window on the same panel, with and without the flag.
  # `mai` first, so par("pin") is the same panel render_base() fitted against.
  graphics::par(cex = 1, mai = base_mai(NULL, NULL, NULL))
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, sum(f$col_w)), ylim = c(0, f$n_row),
                        asp = 1, xaxs = "i", yaxs = "i")
  good <- graphics::par("usr")
  pin <- graphics::par("pin")

  # The one line the code on main omits.
  graphics::plot.window(xlim = c(0, sum(f$col_w)), ylim = c(0, f$n_row), asp = 1)
  bad <- graphics::par("usr")

  expect_equal(good, r$usr)

  # 4% a side, so each range comes back 8% too wide -- on BOTH axes, because
  # `asp = 1` locks them together.
  expect_equal(diff(bad[1:2]), 1.08 * diff(good[1:2]))
  expect_equal(diff(bad[3:4]), 1.08 * diff(good[3:4]))

  # And that is the corruption: one user unit is no longer one cell. Every inch
  # converted through this window is 8% wrong, silently.
  expect_equal(diff(good[1:2]) / pin[[1L]], 1 / r$u)
  expect_false(isTRUE(all.equal(diff(bad[1:2]) / pin[[1L]], 1 / r$u)))
})

test_that("a cell drawn from the resolved table is square in device space", {
  local_null_pdf(width = 9, height = 4)
  f <- fx(matrix(1:9, nrow = 3))
  r <- draw(f)
  v <- r$cells[r$cells$kind == "value", ]
  # Inches, from paint_resolve().
  expect_equal(v$xr - v$xl, v$yt - v$yb)
  # And the window agrees, so a square cell is drawn square.
  expect_equal((r$usr[[2L]] - r$usr[[1L]]) / r$pin[[1L]],
               (r$usr[[4L]] - r$usr[[3L]]) / r$pin[[2L]])
})

# ---------------------------------------------------------------------------
# two-tone text
# ---------------------------------------------------------------------------

test_that("drawing emits no warnings -- in particular not text()'s label truncation", {
  local_null_pdf(width = 7, height = 5)
  # `text(x = 0.5, labels = c("0.333", "333"), col = c("black", "grey70"))` warns
  # "length(labels) > max(length(x), length(y)); 'labels' truncated to length 1"
  # and draws ONE span. If render_base() ever tries to two-tone with a colour
  # vector, this is the test that catches it.
  for (f in fixtures()) {
    expect_no_warning(draw(f, graph_title = "t", graph_subtitle = "s"))
  }
  # A 3x3 on a 7x5in device fits comfortably, so the floor warning is not what
  # is being suppressed here.
  expect_false(draw(fixtures()$matrix)$floored)
})

test_that("two-tone digits reach the device as TWO spans, one grey", {
  skip_if_not_installed("svglite")
  svg <- tempfile(fileext = ".svg")
  on.exit(unlink(svg), add = TRUE)

  f <- fx(matrix(c(123456.789, 1 / 3, 100000, 0.5), nrow = 2))
  v <- f$cells[f$cells$kind == "value", ]
  expect_true(any(nzchar(v$insig))) # or this test is vacuous

  svglite::svglite(svg, width = 7, height = 5)
  render_base(f$cells, f$col_w, f$n_row)
  grDevices::dev.off()

  txt <- readLines(svg, warn = FALSE)
  txt <- paste(txt, collapse = "\n")

  # Both inks are present, so the value really was split into two spans.
  grey_hex <- grDevices::rgb(
    t(grDevices::col2rgb(paint_opts()$grey)),
    maxColorValue = 255
  )
  expect_true(grepl(grey_hex, txt, ignore.case = TRUE))
  expect_true(grepl("#000000", txt, ignore.case = TRUE))

  # The black span and the grey span of "123457." are separate <text> elements.
  expect_true(grepl(">123<", txt, fixed = TRUE))
  expect_true(grepl(">457.<", txt, fixed = TRUE))
  # And the whole token was never drawn as one label.
  expect_false(grepl(">123457.<", txt, fixed = TRUE))
})

test_that("the drawn spans butt up: dx_insig is dx_sig + w(sig), measured live", {
  local_null_pdf(width = 7, height = 5)
  f <- fx(matrix(c(123456.789, 1 / 3, 100000, 0.5), nrow = 2))
  r <- draw(f)

  # `render_base()` pins par(cex = 1) so that `measure_base()`'s `pt/par("ps")`
  # really is a size in points. Re-measure the way it did.
  graphics::par(cex = 1)
  graphics::plot.new()
  m <- measure_base(paint_opts()$family)
  cs <- r$cells
  w_sig <- numeric(nrow(cs))
  for (p in unique(cs$fontsize)) {
    k <- which(cs$fontsize == p)
    w_sig[k] <- m$w(cs$sig[k], p)
  }
  expect_equal(cs$dx_insig, cs$dx_sig + w_sig)
})

# ---------------------------------------------------------------------------
# the legibility floor is a THRESHOLD, not a clamp
# ---------------------------------------------------------------------------

test_that("render_base() warns below the floor, and still draws at the honest size", {
  local_null_pdf(width = 3, height = 3)
  f <- fx(matrix(1:600, nrow = 30, ncol = 20), show_all = TRUE)

  expect_warning(r <- draw(f), "legibility floor")
  expect_true(r$floored)
  expect_lt(r$fontsize, paint_opts()$min_pt)
  # The bug this replaces: `max(fontsize, min_pt)` would have produced exactly 5
  # and smeared the digits on top of each other.
  expect_false(isTRUE(all.equal(r$fontsize, paint_opts()$min_pt)))

  # And it is silenceable, which is what the painter's `paintr.warn_floor` option
  # threads down.
  expect_no_warning(draw(f, warn_floor = FALSE))
})

# ---------------------------------------------------------------------------
# the bands themselves
# ---------------------------------------------------------------------------

test_that("base_mai() reserves a band only for the text that exists", {
  none <- base_mai(NULL, NULL, NULL)
  ttl <- base_mai("t", NULL, NULL)
  both <- base_mai("t", "s", NULL)
  noted <- base_mai("t", "s", "# 1 more row")

  expect_length(none, 4L)
  expect_lt(none[[3L]], ttl[[3L]])
  expect_lt(ttl[[3L]], both[[3L]])
  expect_equal(both[[1L]], none[[1L]]) # no note, no bottom band
  expect_gt(noted[[1L]], both[[1L]])
  # Left and right never move.
  expect_equal(none[[2L]], noted[[2L]])
  expect_equal(none[[4L]], noted[[4L]])
  # "" and NA are not text.
  expect_equal(base_mai("", NA_character_, NULL), none)
})

test_that("render_base() draws every structure without error, character included", {
  local_null_pdf(width = 7, height = 5)
  for (data in list(
    1:3,
    c(1.5, 2),
    letters,
    c(TRUE, FALSE, NA),
    factor(c("a", "b")),
    c(NA, NaN, Inf, -Inf),
    c(1, 1e15),
    matrix(letters[1:6], nrow = 2),
    matrix(1:900, nrow = 30, ncol = 30),
    iris,
    data.frame(x = 1:2, y = I(list(1:3, "z")))
  )) {
    f <- fx(data)
    before <- graphics::par(no.readonly = TRUE)
    expect_no_error(draw(f, graph_title = "t", note = f$note))
    expect_equal(graphics::par(no.readonly = TRUE), before)
  }
})

# ---------------------------------------------------------------------------
# the chrome is fitted to the width -- title, subtitle and note
# ---------------------------------------------------------------------------
#
# `draw_bands()` used to draw each band at a FIXED point size, so a title wider
# than the device ran off the right edge and clipped. It now shrinks each band to
# the drawable width and, at the legibility floor, truncates it with an ellipsis.
#
# `base_mtext()` is `base_text()`'s sibling from test-grob.R: it mocks
# `graphics::mtext` and catches every band call at the one moment it exists. Each
# capture also records the drawable width, the device `ps`, and the string's width
# AT THE DRAWN cex -- all measured on the draw device, inside the deferred
# expression, because after `render_base()` returns the device is gone and `par()`
# is restored to something else entirely.

base_mtext <- function(f, ..., opts = paint_opts(), width = 7, height = 7) {
  got <- list()
  testthat::local_mocked_bindings(
    mtext = function(text, side, cex, family, ...) {
      got[[length(got) + 1L]] <<- list(
        text = text, side = side, cex = cex,
        avail = graphics::grconvertX(1, "ndc", "user") - graphics::par("usr")[[1L]],
        ps = graphics::par("ps"),
        w = graphics::strwidth(text, cex = cex, family = family)
      )
      invisible(NULL)
    },
    .package = "graphics"
  )
  grDevices::pdf(NULL, width = width, height = height)
  on.exit(grDevices::dev.off(), add = TRUE)
  render_base(f$cells, f$col_w, f$n_row, opts = opts, warn_floor = FALSE, ...)
  got
}

mt_get <- function(got, pattern) {
  hit <- Filter(function(c) grepl(pattern, c$text), got)
  if (length(hit) == 0L) NULL else hit[[1L]]
}

test_that("fit_band() keeps, shrinks, then truncates a string to the width", {
  local_null_pdf(width = 3.2, height = 3.2)
  graphics::par(cex = 1) # render_base() pins this; pt / ps is a size in points only here
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 10), ylim = c(0, 10), asp = 1, xaxs = "i", yaxs = "i")
  usr <- graphics::par("usr")
  ps <- graphics::par("ps")
  avail <- graphics::grconvertX(1, "ndc", "user") - usr[[1L]]
  w <- function(s, p) graphics::strwidth(s, cex = p / ps, family = "mono")

  # Fits already: pt and text are handed back untouched, never enlarged.
  short <- fit_band("ab", 12, avail, ps, "mono", min_pt = 5)
  expect_equal(short$pt, 12)
  expect_equal(short$text, "ab")

  # Too wide: shrinks below the design size, stays above the floor, and the
  # SHRUNK string still fits -- it is not truncated.
  long <- "Data Object: data.frame(a = 1:3, b = 4:6)"
  fit <- fit_band(long, 12, avail, ps, "mono", min_pt = 5)
  expect_lt(fit$pt, 12)
  expect_gte(fit$pt, 5)
  expect_equal(fit$text, long)
  expect_lte(w(fit$text, fit$pt), avail + 1e-9)

  # Far too wide even for the floor: drawn at min_pt, truncated with the ellipsis,
  # still fits, and never emptied.
  huge <- paste(rep(long, 20), collapse = " ")
  cut <- fit_band(huge, 12, avail, ps, "mono", min_pt = 5)
  expect_equal(cut$pt, 5)
  expect_match(cut$text, "\\.\\.\\.$")
  expect_lte(w(cut$text, cut$pt), avail + 1e-9)
  expect_gt(nchar(cut$text), nchar("..."))
})

test_that("a title too wide for the device is shrunk to fit, not clipped", {
  # The reported reproduction: this exact title clipped off a 3.2 x 2.6in device.
  f <- fx(data.frame(a = 1:3, b = 4:6))
  title <- "Data Object: data.frame(a = 1:3, b = 4:6)"
  got <- base_mtext(f, graph_title = title, width = 3.2, height = 2.6)

  ttl <- mt_get(got, "^Data Object")
  expect_false(is.null(ttl))
  # Strictly smaller than the design size...
  expect_lt(ttl$cex, 12 / ttl$ps)
  # ...and the drawn string fits inside the drawable width.
  expect_lte(ttl$w, ttl$avail + 1e-9)
  # Shrunk, not truncated -- the whole title is still there.
  expect_equal(ttl$text, title)
})

test_that("a title that already fits is drawn unchanged at its design size", {
  f <- fx(matrix(1:4, nrow = 2))
  got <- base_mtext(f, graph_title = "Title", width = 7, height = 7)

  ttl <- mt_get(got, "^Title$")
  expect_false(is.null(ttl))
  # Exactly the design size, to the bit: a fitting band is never touched.
  expect_equal(ttl$cex, 12 / ttl$ps)
  expect_equal(ttl$text, "Title")
})

test_that("an extremely long title at a tiny device is truncated with an ellipsis", {
  f <- fx(matrix(1:4, nrow = 2))
  title <- paste(rep("Data Object: data.frame(a = 1:3, b = 4:6)", 8), collapse = " ")
  got <- base_mtext(f, graph_title = title, width = 1.8, height = 1.8)

  ttl <- mt_get(got, "^Data Object")
  expect_false(is.null(ttl))
  # Drawn at the floor, ending in the ellipsis, and it fits.
  expect_equal(ttl$cex, 5 / ttl$ps)
  expect_match(ttl$text, "\\.\\.\\.$")
  expect_lte(ttl$w, ttl$avail + 1e-9)
  # Not emptied: real characters survive ahead of the ellipsis.
  expect_gt(nchar(ttl$text), nchar("..."))
})

test_that("the subtitle is fitted to the width exactly like the title", {
  f <- fx(data.frame(a = 1:3, b = 4:6))
  sub <- "Dimensions: 3 rows x 2 columns | Data Type: data.frame"
  got <- base_mtext(f, graph_subtitle = sub, width = 3.2, height = 2.6)

  s <- mt_get(got, "^Dimensions")
  expect_false(is.null(s))
  expect_lt(s$cex, 9 / s$ps) # smaller than the design subtitle size
  expect_lte(s$w, s$avail + 1e-9)
})

test_that("the note band is fitted to the width like the title and subtitle", {
  f <- fx(matrix(1:4, nrow = 2))
  note <- paste(rep("# 12345 more rows", 6), collapse = " ")
  got <- base_mtext(f, note = note, width = 2.4, height = 2.4)

  n <- mt_get(got, "more rows")
  expect_false(is.null(n))
  expect_equal(n$side, 1) # drawn below the panel
  expect_lt(n$cex, 8 / n$ps)
  expect_lte(n$w, n$avail + 1e-9)
})

test_that("a picture does not follow settings that the caller made for other plots", {
  skip_if_not_installed("svglite")
  draw_after <- function(...) {
    file <- withr::local_tempfile(fileext = ".svg")
    svglite::svglite(file, width = 6, height = 4)
    graphics::par(...)
    paint_matrix(matrix(c(1.5, NA, 2000, 4), 2), show_indices = "cell")
    grDevices::dev.off()
    readLines(file)
  }
  usual <- draw_after(las = 0)
  expect_identical(draw_after(las = 2), usual)
  expect_identical(draw_after(srt = 90), usual)
  expect_identical(draw_after(lty = 2), usual)
})
