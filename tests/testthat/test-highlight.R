# Every kind of data --------------------------------------------------------------
# `inherits(letters, "vector")` is FALSE, so the kind of data has to be asked for with
# `is.atomic()` and the like. An S3 method for "vector" would never be used.

test_that("highlight_data() accepts character and logical vectors, and data frames", {
  expect_no_error(highlight_data(letters))
  expect_no_error(highlight_data(c(TRUE, FALSE)))
  expect_no_error(highlight_data(iris))

  # ...and each one comes back with the right shape.
  expect_length(highlight_data(letters), 26L)
  expect_length(highlight_data(c(TRUE, FALSE)), 2L)
  expect_equal(dim(highlight_data(iris)), dim(iris))
})

test_that("highlighting a character vector marks the right elements", {
  out <- highlight_locations(letters, c(2, 4))

  expect_type(out, "logical")
  expect_length(out, 26L)
  expect_equal(which(out), c(2L, 4L))
})

test_that("highlighting a logical vector marks the right elements", {
  out <- highlight_data(c(TRUE, FALSE, TRUE, NA), locations = 3)

  expect_type(out, "logical")
  expect_length(out, 4L)
  expect_equal(which(out), 3L)
})

# The dispatch battery ---------------------------------------------------------

test_that("every supported 1D structure returns an all-FALSE mask of its own length", {
  cases <- list(
    integer   = 1:3,
    double    = c(1.5, 2),
    character = letters,
    logical   = c(TRUE, FALSE),
    factor    = factor(c("a", "b", "a")),
    date      = Sys.Date() + 0:4,
    posixct   = as.POSIXct("2026-07-12 10:00:00", tz = "UTC") + 0:2,
    complex   = complex(real = 1:3, imaginary = 3:1),
    special   = c(NA, NaN, Inf, -Inf)
  )

  for (nm in names(cases)) {
    x <- cases[[nm]]
    expect_no_error(highlight_data(x))
    out <- highlight_data(x)
    expect_type(out, "logical")
    expect_length(out, length(x))
    expect_false(any(out), info = nm)
  }
})

test_that("locations work on every supported 1D structure", {
  cases <- list(
    1:3,
    c(1.5, 2, 3),
    letters[1:3],
    c(TRUE, FALSE, TRUE),
    factor(c("a", "b", "c")),
    Sys.Date() + 0:2,
    complex(real = 1:3, imaginary = 3:1)
  )

  for (x in cases) {
    expect_equal(which(highlight_locations(x, c(1, 3))), c(1L, 3L))
  }
})

# Data frames ------------------------------------------------------------------

test_that("highlight_data() returns a logical matrix matching dim() of a data frame", {
  out <- highlight_data(iris)

  expect_true(is.matrix(out))
  expect_type(out, "logical")
  expect_equal(dim(out), dim(iris))
  expect_false(any(out))
})

test_that("data frame columns can be selected BY NAME", {
  out <- highlight_columns(iris, "Sepal.Width")

  expect_equal(dim(out), dim(iris))
  expect_true(all(out[, 2L]))
  expect_false(any(out[, -2L]))
})

test_that("data frame columns can be selected by several names at once", {
  out <- highlight_columns(iris, c("Sepal.Length", "Species"))

  expect_true(all(out[, c(1L, 5L)]))
  expect_false(any(out[, c(2L, 3L, 4L)]))
})

test_that("data frame columns can be selected BY INDEX", {
  by_index <- highlight_columns(iris, 2)
  by_name <- highlight_columns(iris, "Sepal.Width")

  expect_equal(by_index, by_name)
})

test_that("data frame rows can be selected by index and by row name", {
  df <- data.frame(a = 1:3, b = letters[1:3], row.names = c("x", "y", "z"))

  by_index <- highlight_rows(df, 2)
  by_name <- highlight_rows(df, "y")

  expect_equal(dim(by_index), c(3L, 2L))
  expect_true(all(by_index[2L, ]))
  expect_false(any(by_index[c(1L, 3L), ]))
  expect_equal(by_name, by_index)
})

test_that("a data frame accepts rows and columns together", {
  out <- highlight_data(iris, rows = 1, columns = "Species")

  expect_true(all(out[1L, ]))
  expect_true(all(out[, 5L]))
  expect_equal(sum(out), nrow(iris) + ncol(iris) - 1L)
})

test_that("a data frame accepts locations as an m by 2 matrix", {
  locations <- rbind(
    c(1, 1),
    c(2, 5),
    c(150, 3)
  )
  out <- highlight_locations(iris, locations)

  expect_equal(dim(out), dim(iris))
  expect_equal(sum(out), 3L)
  expect_true(out[1L, 1L])
  expect_true(out[2L, 5L])
  expect_true(out[150L, 3L])
})

test_that("data frame locations may name their columns", {
  locations <- cbind(c("1", "2"), c("Sepal.Length", "Species"))
  out <- highlight_locations(iris, locations)

  expect_equal(sum(out), 2L)
  expect_true(out[1L, 1L])
  expect_true(out[2L, 5L])
})

test_that("a data frame with a list column can still be highlighted", {
  df <- data.frame(a = 1:2)
  df$b <- list(1:3, letters)

  out <- highlight_columns(df, "b")

  expect_equal(dim(out), c(2L, 2L))
  expect_true(all(out[, 2L]))
  expect_false(any(out[, 1L]))
})

test_that("a zero-row data frame yields a zero-row mask", {
  out <- highlight_data(iris[0, ])

  expect_equal(dim(out), c(0L, 5L))
})

# Matrices: the existing API must not break ------------------------------------

test_that("the documented matrix examples still produce the same answers", {
  x <- matrix(1:12, nrow = 4)

  locations <- rbind(
    c(1, 3),
    c(2, 2),
    c(4, 1)
  )
  out <- highlight_locations(x, locations)
  expect_equal(dim(out), c(4L, 3L))
  expect_equal(sum(out), 3L)
  expect_true(out[1L, 3L])
  expect_true(out[2L, 2L])
  expect_true(out[4L, 1L])

  expect_true(all(highlight_rows(x, rows = c(1, 3))[c(1L, 3L), ]))
  expect_false(any(highlight_rows(x, rows = c(1, 3))[c(2L, 4L), ]))

  expect_true(all(highlight_columns(x, columns = ncol(x))[, 3L]))
  expect_true(all(highlight_columns(x, columns = 1)[, 1L]))

  both <- highlight_data(x, rows = 1, columns = 1)
  expect_equal(sum(both), 4L + 3L - 1L)
})

test_that("the documented vector example still produces the same answer", {
  vec <- c(3, NA, -1, 2, NaN, Inf, 42)
  out <- highlight_data(vec, locations = c(2, 4, 6))

  expect_length(out, 7L)
  expect_equal(which(out), c(2L, 4L, 6L))
})

test_that("a bare vector of locations still linear-indexes a matrix", {
  # Undocumented, but it worked before: ncol(vector) is NULL, so the old
  # stopifnot(ncol(locations) == 2) passed vacuously and `[<-` linear-indexed.
  x <- matrix(1:12, nrow = 4)
  out <- highlight_data(x, locations = c(1, 6))

  expect_equal(sum(out), 2L)
  expect_true(out[1L, 1L])
  expect_true(out[2L, 2L])
})

test_that("matrix rows and columns can be selected by dimname", {
  x <- matrix(1:4, nrow = 2, dimnames = list(c("r1", "r2"), c("c1", "c2")))

  expect_equal(highlight_columns(x, "c2"), highlight_columns(x, 2))
  expect_equal(highlight_rows(x, "r1"), highlight_rows(x, 1))
})

test_that("a character matrix dispatches to the matrix method, not the new character method", {
  x <- matrix(letters[1:6], nrow = 2)
  out <- highlight_columns(x, 2)

  expect_true(is.matrix(out))
  expect_equal(dim(out), c(2L, 3L))
  expect_true(all(out[, 2L]))
})

test_that("a logical matrix dispatches to the matrix method", {
  x <- matrix(c(TRUE, FALSE, TRUE, FALSE), nrow = 2)
  out <- highlight_rows(x, 1)

  expect_true(is.matrix(out))
  expect_equal(dim(out), c(2L, 2L))
})

# Selection semantics ----------------------------------------------------------

test_that("named vectors can be highlighted by name", {
  x <- c(a = 1, b = 2, c = 3)

  # The mask itself carries no names, matching the matrix method, which returns a
  # dimnames-free logical matrix.
  expect_null(names(highlight_locations(x, "b")))
  expect_equal(which(highlight_locations(x, "b")), 2L)
  expect_equal(which(highlight_rows(x, c("a", "c"))), c(1L, 3L))
})

test_that("a logical mask selects, and NA in the mask reads as FALSE", {
  x <- 1:4

  expect_equal(which(highlight_locations(x, c(TRUE, FALSE, NA, TRUE))), c(1L, 4L))
  expect_equal(which(highlight_columns(iris, c(TRUE, FALSE, FALSE, FALSE, FALSE))[1L, ]), 1L)
})

test_that("negative indices exclude, as they do in base R", {
  out <- highlight_locations(1:4, -1)

  expect_equal(which(out), c(2L, 3L, 4L))
})

test_that("NULL selections mark nothing", {
  expect_false(any(highlight_data(letters)))
  expect_false(any(highlight_rows(iris, NULL)))
  expect_false(any(highlight_columns(iris, NULL)))
  expect_false(any(highlight_locations(iris, NULL)))
})

# Errors -----------------------------------------------------------------------

test_that("an unknown column name is a clear error, not a silent miss", {
  expect_error(highlight_columns(iris, "Petal.Wdith"), "Unknown column name")
})

test_that("selecting by name against unnamed data is a clear error", {
  expect_error(highlight_columns(matrix(1:4, 2), "a"), "no column names")
})

test_that("an out-of-range selection errors instead of silently growing the mask", {
  # `logical_vector[10] <- TRUE` on a length-3 vector used to extend it to length
  # 10 and pad with NA, which then fails a downstream dim check with a confusing
  # message. Fail here, where the cause is visible.
  expect_error(highlight_locations(1:3, 10), "out of range")
  expect_error(highlight_columns(iris, 9), "out of range")
})

test_that("a point outside the data errors", {
  expect_error(highlight_locations(iris, rbind(c(1, 9))), "falls outside the data")
  expect_error(highlight_locations(matrix(1:4, 2), rbind(c(3, 1))), "falls outside the data")
})

test_that("points for a 2D structure must have exactly two columns", {
  expect_error(
    highlight_locations(iris, cbind(1:2, 1:2, 1:2)),
    "two columns"
  )
})

test_that("points for a 1D structure must be a vector", {
  expect_error(
    highlight_locations(letters, rbind(c(1, 2))),
    "cells to highlight must be a vector"
  )
})

# Arrays -----------------------------------------------------------------------
# What a painter can draw, highlight_data() can mask. A mask has the shape of the data. An
# array that is treated as the vector it is stored as gives a wrong one without any error:
#
#   highlight_data(array(1:24, c(2, 3, 4)), rows = 1)
#
# marks twelve cells, one row in each of four slices, and not the first of 24 elements.

test_that("a 3D array masks with its SHAPE, never flattened", {
  mask <- highlight_data(array(1:24, c(2, 3, 4)), rows = 1)

  # The wrong answer it used to give -- a bare logical of length 24, no `dim`, ONE
  # TRUE -- pinned so it cannot come back.
  expect_equal(dim(mask), c(2L, 3L, 4L))
  expect_type(mask, "logical")
  expect_equal(sum(mask), 12L)
  expect_true(all(mask[1, , ]))
  expect_false(any(mask[2, , ]))
})

test_that("rank 4 masks, and rank 1 is still refused", {
  m4 <- highlight_data(array(1:16, c(2, 2, 2, 2)), rows = 1)
  expect_equal(dim(m4), c(2L, 2L, 2L, 2L))
  expect_equal(sum(m4), 8L)

  # Nothing draws a rank-1 array, so nothing may mask one.
  expect_error(highlight_data(array(1:3, 3), rows = 1), "dimension")
})

test_that("a 2D array masks as the matrix that it is", {
  # The mask must be the matrix mask, exactly.
  a2 <- array(1:6, c(2, 3))

  expect_no_error(highlight_data(a2, rows = 1))
  expect_equal(dim(highlight_data(a2, rows = 1)), c(2L, 3L))
  expect_equal(sum(highlight_data(a2, rows = 1)), 3L)
  expect_identical(
    highlight_data(a2, rows = 1),
    highlight_data(matrix(1:6, nrow = 2), rows = 1)
  )
  expect_identical(
    highlight_data(a2, columns = 2, locations = rbind(c(2, 3))),
    highlight_data(matrix(1:6, nrow = 2), columns = 2, locations = rbind(c(2, 3)))
  )
})

# The table bug ----------------------------------------------------------------
# paint_matrix() DRAWS a 2D table, but highlight_data() REFUSED one: `.class2()` of a
# table is "table" alone -- a classed object dispatches on its own class vector only --
# so .matrix never fired and control landed on .default:
#
#   highlight_data(table(a, b), rows = 1) -> "We currently do not support ... table"
#
# That breaks the governing invariant: IF A PAINTER CAN DRAW IT, highlight_data() MUST
# BE ABLE TO MASK IT. `table(a, b)` is the structure a paintr user would most want to
# highlight a row of.

test_that("the table bug: a 2D table can be highlighted", {
  tab <- table(c("a", "b", "a"), c("x", "x", "y"))

  expect_no_error(highlight_data(tab, rows = 1))
  expect_equal(dim(highlight_data(tab, rows = 1)), c(2L, 2L))
  expect_equal(sum(highlight_data(tab, rows = 1)), 2L)
})

test_that("the table bug: the 2D table mask EQUALS the plain matrix mask", {
  tab <- table(c("a", "b", "a"), c("x", "x", "y"))
  # The same numbers, the same names, but a plain matrix. The table method delegates to
  # the matrix method rather than copying it, so these cannot drift apart.
  mat <- matrix(
    as.vector(tab),
    nrow = nrow(tab), ncol = ncol(tab),
    dimnames = dimnames(tab)
  )

  expect_identical(highlight_data(tab, rows = 1), highlight_data(mat, rows = 1))
  expect_identical(highlight_data(tab, columns = 2), highlight_data(mat, columns = 2))
  expect_identical(
    highlight_data(tab, locations = rbind(c(1, 2), c(2, 1))),
    highlight_data(mat, locations = rbind(c(1, 2), c(2, 1)))
  )
  # Names, too: a table's dimnames are where its row and column names live.
  expect_identical(highlight_data(tab, rows = "a"), highlight_data(mat, rows = "a"))
  expect_identical(highlight_data(tab, columns = "y"), highlight_data(mat, columns = "y"))
})

test_that("the table bug: a 1-D table is refused, and a 4-D one is MASKED", {
  # 1D: table(x). Nothing paints it, so nothing may mask it. That half of the
  # invariant has not moved and does not.
  expect_error(highlight_data(table(c("a", "b", "a")), rows = 1), "fewer than two")

  # 4D: Titanic. `paint_array()` draws it, so `highlight_data()` masks it -- the
  # invariant is "if a painter can draw it, highlight_data() can mask it", and the
  # painter is what changed.
  m <- highlight_data(Titanic, rows = 1)
  expect_equal(dim(m), dim(Titanic))
  # No dimnames on the mask, just as for a matrix, so it is indexed by position.
  expect_null(dimnames(m))
  expect_true(all(m[1, , , ]))
  expect_equal(sum(m), 8L)
})

test_that("unsupported structures still hit the .default error", {
  # A BARE list is now painted, so it is now masked -- the invariant is that the two
  # sets are the same set. A CLASSED list is neither.
  expect_equal(dim(highlight_data(list(1, 2))), c(1L, 2L))
  expect_error(
    highlight_data(as.POSIXlt(Sys.time()), rows = 1),
    "We currently do not support the data structure of"
  )
  expect_error(
    highlight_data(mean),
    "We currently do not support the data structure of"
  )
})

# ---------------------------------------------------------------------------
# whatever paint_vector() draws can be highlighted
# ---------------------------------------------------------------------------

test_that("every kind of vector that paint_vector() draws has a mask", {
  drawn <- list(
    double = c(1.5, 2), integer = 1:2, character = c("a", "b"), logical = c(TRUE, NA),
    complex = c(1i, 2), raw = as.raw(1:2), factor = factor(c("a", "b")),
    Date = as.Date("2026-01-01") + 0:1, POSIXct = as.POSIXct("2026-01-01", tz = "UTC") + 0:1,
    difftime = as.difftime(1:2, units = "mins"), noquote = noquote(c("a", "b")),
    own_class = structure(1:2, class = "mine")
  )
  for (kind in names(drawn)) {
    x <- drawn[[kind]]
    expect_true(is_paint_vector(x), info = kind)
    expect_identical(highlight_data(x, locations = 2), c(FALSE, TRUE), info = kind)
  }
})

test_that("a message about a selection reads as a sentence, whatever is selected", {
  message_of <- function(expr) conditionMessage(tryCatch(expr, error = identity))
  v <- c(a = 1, b = 2)
  m <- matrix(1:4, 2, dimnames = list(c("r", "s"), c("x", "y")))
  said <- c(
    message_of(highlight_data(unname(v), rows = "a")),
    message_of(highlight_data(v, rows = "z")),
    message_of(highlight_data(v, rows = 1i)),
    message_of(highlight_data(v, rows = NA_real_)),
    message_of(highlight_data(v, rows = c(-1, 1))),
    message_of(highlight_data(v, rows = 9)),
    message_of(highlight_data(m, locations = cbind(9, 1))),
    message_of(highlight_data(unname(m), locations = cbind("r", "x")))
  )
  expect_false(any(grepl("\\b[Aa] element|\\b[Aa]n (row|column|cell)", said)))
  expect_match(said[[1]], "the data has no element names")
  expect_match(said[[2]], "Unknown element name: z")
  expect_match(said[[8]], "the data has no row names")
})

test_that("a refusal lists the classes of the data apart from each other", {
  expect_error(highlight_data(as.POSIXlt("2026-01-01", tz = "UTC")), "POSIXlt, POSIXt")
})

test_that("a class on a matrix, an array or a data frame does not hide what it is", {
  m <- matrix(1:4, 2, dimnames = list(c("r", "s"), NULL))
  first_row <- matrix(c(TRUE, FALSE, TRUE, FALSE), 2)
  drawn <- list(
    noquote = noquote(m), own_class = structure(m, class = "mine"),
    difftime = structure(m, class = "difftime", units = "mins"),
    list_cells = matrix(list(1, "a", TRUE, NULL), 2, dimnames = dimnames(m))
  )
  for (kind in names(drawn)) {
    expect_true(painter_shape("matrix")$accepts(drawn[[kind]]), info = kind)
    expect_identical(highlight_data(drawn[[kind]], rows = "r"), first_row, info = kind)
  }
  cube <- structure(array(1:8, c(2, 2, 2)), class = "mine")
  expect_identical(highlight_data(cube, rows = 1)[1, , ], matrix(TRUE, 2, 2))
})

test_that("a point outside the data is reported by the coordinate that is wrong", {
  m <- matrix(1:12, 3)
  expect_error(highlight_locations(m, rbind(c(0, 1), c(3, 1))), "but 0 was requested")
  expect_error(highlight_locations(m, 13), "between 1 and 12, but 13 was requested")
})

test_that("nothing is still nothing to highlight", {
  expect_error(highlight_data(NULL), "do not support")
  expect_error(paint_vector(NULL), "is of a `vector` type")
})

test_that("a message about single cells fits whichever argument they were given to", {
  # The painters take them as `highlight_locations`, and the helpers as `locations`.
  cube <- array(1:12, c(2, 3, 2))
  grid <- matrix(1:4, 2)
  wrong <- list(
    quote(paint_array(cube, highlight_locations = 5)),
    quote(highlight_locations(cube, 5)),
    quote(paint_matrix(grid, highlight_locations = cbind(1, 1, 1))),
    quote(paint_vector(1:3, highlight_locations = cbind(1, 1)))
  )
  for (call in wrong) {
    said <- conditionMessage(tryCatch(eval(call), error = identity))
    expect_match(said, "cells to highlight must be", info = deparse(call))
    expect_false(grepl("`locations`", said, fixed = TRUE), info = deparse(call))
  }
})
