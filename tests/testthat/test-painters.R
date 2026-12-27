# The ten painters share one path. Each is an argument list and one line that hands
# its own frame to `paint_picture()` or `gpaint_picture()`, so what needs pinning is
# that hand-over: the title, the order of the checks, and that no argument is lost.

my_vector <- 1:3
my_matrix <- matrix(1:4, nrow = 2)
my_frame <- data.frame(a = 1:2, b = c("x", "y"))
my_list <- list(a = 1:2, b = "x")
my_array <- array(1:8, dim = c(2, 2, 2))

# Every exported painter and alias, with the name of something it draws.
painted <- c(
  paint_vector = "my_vector", gpaint_vector = "my_vector",
  paint_matrix = "my_matrix", gpaint_matrix = "my_matrix",
  paint_data_frame = "my_frame", gpaint_data_frame = "my_frame",
  paint_df = "my_frame", gpaint_df = "my_frame",
  paint_list = "my_list", gpaint_list = "my_list",
  paint_array = "my_array", gpaint_array = "my_array"
)

local_page <- function(env = parent.frame()) {
  grDevices::pdf(NULL, width = 7, height = 5)
  withr::defer(grDevices::dev.off(), envir = env)
}

test_that("this file covers every exported painter", {
  exported <- grep("^g?paint_", getNamespaceExports("paintr"), value = TRUE)
  expect_setequal(names(painted), setdiff(exported, "paint_size"))
})

test_that("a painter titles its picture with the expression it was given", {
  skip_if_not_installed("ggplot2")
  local_page()
  for (fn in names(painted)) {
    drawn <- eval(call(fn, as.name(painted[[fn]])))
    title <- if (inherits(drawn, "ggplot")) drawn$labels$title else drawn$graph_title
    expect_identical(title, paste("Data Object:", painted[[fn]]), info = fn)
  }
})

test_that("data of the wrong type is reported before any other argument is looked at", {
  skip_if_not_installed("ggplot2")
  for (fn in names(painted)) {
    # No painter draws a function.
    expect_error(
      eval(call(fn, quote(mean), max_rows = quote(stop("looked at max_rows")))),
      "Please double-check the data supplied is of an? `",
      info = fn
    )
  }
})

test_that("an error about the data does not name an internal function", {
  skip_if_not_installed("ggplot2")
  for (fn in names(painted)) {
    err <- tryCatch(eval(call(fn, quote(mean))), error = identity)
    expect_null(conditionCall(err), info = fn)
  }
})

test_that("a painter called without data says that data is missing", {
  skip_if_not_installed("ggplot2")
  for (fn in names(painted)) {
    err <- tryCatch(eval(call(fn)), error = identity)
    expect_match(conditionMessage(err), "argument \"data\" is missing", info = fn)
    expect_null(conditionCall(err), info = fn)
  }
})

test_that("`family = NULL` leaves the font to the device, as it does in `text()`", {
  skip_if_not_installed("ggplot2")
  local_page()
  for (fn in names(painted)) {
    expect_no_error({
      drawn <- eval(call(fn, as.name(painted[[fn]]), family = NULL))
      if (inherits(drawn, "ggplot")) print(drawn)
    })
  }
})

test_that("the base and ggplot2 painters of a structure take the same arguments", {
  for (fn in grep("^paint_", names(painted), value = TRUE)) {
    expect_identical(
      formals(get(fn)), formals(get(paste0("g", fn))),
      info = fn
    )
  }
})

test_that("no painter has an argument that the shared path does not read", {
  # An argument is read by the cell builder or the layout options because it has the
  # same name there. These are the ones that `build_picture()` reads itself.
  read_here <- c(
    "graph_title", "graph_subtitle",
    "highlight_rows", "highlight_columns", "highlight_locations"
  )
  known <- c(names(formals(paint_cells)), names(formals(paint_opts)), read_here)
  for (fn in names(painted)) {
    expect_identical(setdiff(names(formals(get(fn))), known), character(), info = fn)
  }
})

test_that("a matrix has no slices to name, although a matrix drawn as an array may be asked", {
  local_page()
  expect_error(paint_matrix(my_matrix, show_dimnames = "slice"), "show_dimnames")
  # Code that draws arrays of any rank should not have to leave "slice" out for some.
  expect_no_error(paint_array(my_matrix, show_dimnames = "slice"))
})

test_that("a wrong limit is reported under the name that was typed", {
  named <- matrix(1:4, 2, dimnames = list(c("first", "second"), c("left", "right")))
  cube <- array(1:24, 2:4)
  expect_error(paint_matrix(named, max_rows = 0), "`max_rows` must be")
  expect_error(paint_matrix(named, max_cols = NA), "`max_cols` must be")
  expect_error(paint_matrix(named, max_rows = "many"), "`max_rows` must be")
  expect_error(paint_array(cube, max_rows = 1:2), "`max_rows` must be")
  expect_error(paint_array(cube, max_slices = 0), "`max_slices` must be")
  expect_error(paint_array(cube, max_slices = 0, slices_per_row = 2), "`max_slices` must be")
  expect_error(paint_matrix(named, max_name_chars = 2), "`max_name_chars` must be")
  expect_error(paint_matrix(named, max_name_chars = NA), "`max_name_chars` must be")
  expect_error(paint_vector("abcdefgh", max_chars = 2), "`max_chars` must be")
})

test_that("`Inf` is no limit", {
  tall <- matrix(1:60, 30)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  cells <- suppressWarnings(paint_matrix(tall, max_rows = Inf)$cells)
  expect_equal(sum(cells$kind == "value"), 60)
  expect_false(any(cells$kind == "ellipsis"))

  # Nor for text and names, which are then drawn whole.
  text <- strrep("t", 40)
  name <- strrep("n", 20)
  long <- matrix(text, dimnames = list("r", name))
  expect_silent({
    cells <- paint_cells(long, show_indices = "cell", max_chars = Inf, max_name_chars = Inf)
  })
  expect_true(text %in% cells$sig)
  expect_true(sprintf("[\"r\", \"%s\"]", name) %in% cells$sig)

  # Any number of slices fits in one row.
  cells <- paint_cells(array(1:24, c(2, 2, 6)), slices_per_row = Inf, show_all = TRUE)
  expect_equal(cells$row[cells$kind == "slicelabel"], rep(1, 6))
})

test_that("a one-dimensional table is refused with a way out", {
  counts <- table(c("a", "b", "b"))
  expect_error(paint_size(counts), "one dimension")
  expect_error(paint_size(counts), "c(data)", fixed = TRUE)
  expect_named(paint_size(c(counts)), c("width", "height"))
})

test_that("paint_size() refuses what no painter draws, and says what it was given", {
  expect_error(paint_size(lm(mpg ~ wt, mtcars)), "class `lm`")
  expect_error(paint_size(as.POSIXlt("2026-01-01", tz = "UTC")), "class `POSIXlt`")
  expect_null(conditionCall(tryCatch(paint_size(mean), error = identity)))
})
