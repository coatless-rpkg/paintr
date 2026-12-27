# The annotated diagrams in man/figures.
#
# These tests look at the files alone. They do not compare a diagram with what the painters
# draw, so look at the diagrams again when a picture changes.

diagram_names <- c("read", "labels", "mask", "list", "array", "elide")

figures_dir <- function() {
  # The help files of an installed package keep the figures in another place.
  dir <- c(test_path("..", "..", "man", "figures"), system.file("help", "figures", package = "paintr"))
  dir <- dir[dir.exists(dir)]
  if (length(dir) == 0L) skip("The figures are not here")
  dir[[1L]]
}

diagram_files <- function(dir) file.path(dir, paste0("diagram-", diagram_names, ".svg"))

read_svg <- function(path) paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")

test_that("every diagram describes itself to someone who cannot see it", {
  for (path in diagram_files(figures_dir())) {
    svg <- read_svg(path)
    expect_match(svg, "^<svg [^>]*role=\"img\"", info = path)
    ids <- strsplit(sub(".*aria-labelledby=\"([^\"]*)\".*", "\\1", svg), " ")[[1L]]
    expect_length(ids, 2L)
    expect_match(svg, paste0("<title id=\"", ids[[1L]], "\">[^<]{10,}</title>"), info = path)
    expect_match(svg, paste0("<desc id=\"", ids[[2L]], "\">[^<]{80,}</desc>"), info = path)
  }
})

test_that("every diagram is a complete document that loads nothing", {
  for (path in diagram_files(figures_dir())) {
    svg <- read_svg(path)
    # Every tag that is opened is closed, in the right order.
    tags <- regmatches(svg, gregexpr("<[^>]+>", svg))[[1L]]
    open <- character()
    for (tag in tags[!grepl("/>$", tags)]) {
      name <- sub("^</?([a-z]+).*$", "\\1", tag)
      if (startsWith(tag, "</")) {
        expect_identical(open[length(open)], name, info = path)
        open <- open[-length(open)]
      } else {
        open <- c(open, name)
      }
    }
    expect_length(open, 0L)
    expect_false(grepl("&(?!amp;|lt;|gt;|quot;)", svg, perl = TRUE), info = path)
    expect_false(grepl("<script|<image|<foreignObject|@import|url\\(|href=", svg), info = path)
  }
})

test_that("every diagram has a set of colours for a dark page", {
  for (path in diagram_files(figures_dir())) {
    svg <- read_svg(path)
    names_in <- function(css) sort(regmatches(css, gregexpr("--[a-z]+(?=:)", css, perl = TRUE))[[1L]])
    dark <- sub(".*prefers-color-scheme: ?dark\\) ?\\{([^}]*)\\}.*", "\\1", svg)
    light <- sub("@media.*", "", svg)
    expect_gt(length(names_in(light)), 0L)
    expect_identical(names_in(dark), names_in(light), info = path)
    # A colour that is used is a colour that is set.
    used <- unique(regmatches(svg, gregexpr("(?<=var\\()--[a-z]+", svg, perl = TRUE))[[1L]])
    expect_true(all(used %in% names_in(light)), info = path)
  }
})
