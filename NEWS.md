# paintr (development version)

## Documentation

- The website, the help pages and the three articles are rewritten. They describe the
  pictures as paintr draws them.
- Six annotated diagrams show how to read a picture, which label gets which cells, how a
  comparison becomes a highlight, what a list and a data frame have in common, how the
  slices of an array are laid out, and what is drawn of data that is too big.

## Bug fixes

- Several base graphics pictures can share a page, with `par(mfrow = )`, `par(mfcol = )` or
  `layout()`. The plot after a picture used to start a new page, or was drawn on top of the
  picture. The text around a picture is fitted to its panel.
- A picture leaves the caller's `par()` as `plot()` does. A square plot region
  (`par(pty = "s")`) stays square, and `par(new = TRUE)` counts for one picture only.
- A picture no longer follows `par(las = )`, `par(srt = )` and `par(lty = )`, which turned
  its text and dashed its borders.
- `highlight_color` is always the colour that is drawn. `"lemonchiffon"` was replaced by the
  colour of the palette. The default is now `NULL`, which stands for that colour.
- `paint_array()` no longer stops with an error when `max_slices = 1`, which draws the first
  slice, or when `max_cols = 1` is used together with labels.
- `highlight_data()` and its helpers accept everything that the painters draw, such as time
  differences and raw vectors.
- The label inside a cell uses the number of a row or column when its name is empty or is
  used more than once, because such a name does not get the cell. A quote in a name is
  escaped.
- A column of a data frame that is a matrix, as `aggregate()` can make it, says what is in
  each row, like `<dbl [1 x 2]>`. Only the first column of the matrix was drawn.
- `paint_size()` refuses data that no painter draws, such as a fitted model.

## Smaller changes

- Limits such as `max_rows` and `max_chars` accept `Inf`, for no limit. Text such as `"5"`
  is refused.
- An error about a limit names the argument that you typed. A colour that R does not know is
  refused before anything is drawn, also in a `palette` of your own.
- Numbers are formatted about ten times faster.

# paintr 0.0.1

Initial CRAN submission. The package was previously developed as `drawr`.

## Breaking changes

- Numbers draw at three significant figures by default, tunable with `sigfig`.
- Large matrices, vectors, and data frames elide their middle past a size cap,
  overridable with `max_rows`, `max_cols`, or `show_all = TRUE`.
- A data frame's list column shows each element's type and size, like
  `<int [3]>`, instead of a bare `<list>`.

## New features

- `paint_list()` and `gpaint_list()` draw a list, each element a column and its
  values the rows, which is the picture a data frame makes once its columns share
  a length. `show_indices = "cell"` labels cells with the `[[j]][i]` accessor, and
  `summarise = TRUE` collapses each element to a single cell.
- Named vectors, matrix `dimnames()`, and data-frame row names are drawn as
  labels, toggled with `show_names`, `show_dimnames`, and `show_rownames`.
- `paint_data_frame()` and `gpaint_data_frame()` (aliases `paint_df()` and
  `gpaint_df()`) draw a data frame with a per-column type band, controlled by
  `show_names` and `show_types`.
- `gpaint_vector()` completes the `paint_*()` and `gpaint_*()` pairing for every
  structure.
- `paint_size()` returns the device size a structure needs to stay legible, in
  inches, centimetres, or pixels.
- Cell text is fitted to the available space so it no longer overflows, with
  `fontsize` and `family` to override.
- Insignificant trailing digits are greyed rather than dropped, tunable with
  `subtle_digits`.
- Long strings are truncated to `max_chars` with an ellipsis.

## Bug fixes

- Character matrices and vectors render their values instead of a red `Unknown`.
- `highlight_data()` and the `highlight_rows()`, `highlight_columns()`, and
  `highlight_locations()` helpers no longer error on character vectors, logical
  vectors, or data frames, and accept row and column names.
- Graphics parameters are restored after `paint_matrix()` and `paint_vector()`.
- `paint_matrix()`'s type error no longer claims the data should be a `vector`.
