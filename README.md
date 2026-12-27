

<!-- README.md is generated from README.qmd. Please edit that file -->

# paintr <a href="https://r-pkg.thecoatlessprofessor.com/paintr/" alt="paintr"><picture><source media="(prefers-color-scheme: dark)" srcset="man/figures/paintr-logo-dark-animated.svg"><img src="man/figures/paintr-logo-light-animated.svg" width="170" align="right" alt="A hexagonal logo for paintr: a matrix of values whose second row spells 'paintr', one letter to a cell, with a fluorescent pink highlight rolled over that row and the last column."/></picture></a>

<!-- badges: start -->

[![R-CMD-check](https://github.com/coatless-rpkg/paintr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/coatless-rpkg/paintr/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

paintr draws R data structures as pictures. Every value gets a box of
its own, in the place that it has in the data. It is made for teaching
and for learning: you can see what a matrix, a list or an array looks
like, and which code gets which part of it.

<img src="man/figures/diagram-read.svg" width="600" alt="A matrix with two rows and three columns, drawn as a grid of cells, with a note on each part. The label beside the first row, [1, ], is code that gets the whole row. The label above the second column, [, 2], gets the whole column. The label in a cell, [2, 2], gets the value. The filled cells are the ones that were highlighted, here row 1. The missing value is red. The digits after the first three are grey."/>

## Installation

Install paintr from CRAN:

``` r
install.packages("paintr")
```

Or install the development version from GitHub:

``` r
# install.packages("remotes")
remotes::install_github("coatless-rpkg/paintr")
```

## A first picture

``` r
library(paintr)
m <- matrix(c(8, 3, 1, 5, 9, 4), nrow = 2)
paint_matrix(m)
```

<img src="man/figures/README-base-example-1.png" alt="A grid of two rows and three columns under the title Data Object: m. It holds 8, 1 and 9 above 3, 5 and 4." width="600" />

Ask for labels with `show_indices`, and fill the cells that meet a
condition with `highlight_area`:

``` r
paint_matrix(m, show_indices = "cell", highlight_area = m > 4)
```

<img src="man/figures/README-label-example-1.png" alt="The same grid. Under every value is its label, from [1, 1] to [2, 3], and the cells that hold 8, 9 and 5 are filled." width="600" />

Every label is code. The 9 has the label `[1, 3]`, because `m[1, 3]`
gets it.

## Five structures

There is a function for vectors, matrices, data frames, lists and
arrays. Each has a partner that makes the same picture with ggplot2.

| Base graphics | ggplot2 |
|:---|:---|
| [`paint_vector()`](https://r-pkg.thecoatlessprofessor.com/paintr/reference/paint-vector.html) | `gpaint_vector()` |
| [`paint_matrix()`](https://r-pkg.thecoatlessprofessor.com/paintr/reference/paint-matrix.html) | `gpaint_matrix()` |
| [`paint_data_frame()`](https://r-pkg.thecoatlessprofessor.com/paintr/reference/paint-data-frame.html) | `gpaint_data_frame()` |
| [`paint_list()`](https://r-pkg.thecoatlessprofessor.com/paintr/reference/paint-list.html) | `gpaint_list()` |
| [`paint_array()`](https://r-pkg.thecoatlessprofessor.com/paintr/reference/paint-array.html) | `gpaint_array()` |

A **vector** is drawn as a column, or as a row. Its names are code as
well.

``` r
paint_vector(c(mon = 12, tue = 19, wed = 3, thu = 8), layout = "horizontal")
```

<img src="man/figures/README-vector-example-1.png" alt="One row of four cells that hold 12, 19, 3 and 8. Above the cells are the names, written as code: [mon], [tue], [wed] and [thu], each in quotes." width="600" />

A **data frame** has the name and the type of every column above it.

``` r
cars <- mtcars[c("Fiat 128", "Honda Civic", "Volvo 142E"), 1:5]
paint_data_frame(cars)
```

<img src="man/figures/README-data-frame-example-1.png" alt="A table of three cars and five columns. Above the cells are the column names mpg, cyl, disp, hp and drat, each with its type under it. The names of the cars are on the left." width="600" />

A **list** has a column for every element. The columns can have
different lengths, which is what makes a list different from a data
frame.

``` r
paint_list(list(id = 1:3, tags = c("a", "b"), ok = TRUE))
```

<img src="man/figures/README-list-example-1.png" alt="A list with three columns. $id holds 1, 2 and 3, $tags holds a and b, and $ok holds TRUE only. The columns end at different heights." width="600" />

An **array** is a stack of matrices, and its slices are drawn side by
side.

``` r
paint_array(array(1:12, dim = c(2, 3, 2)))
```

<img src="man/figures/README-array-example-1.png" alt="Two blocks of two rows and three columns, with the titles , , 1 and , , 2. The first holds 1 to 6 and the second 7 to 12." width="600" />

## Learn more

- [Getting started with
  paintr](https://r-pkg.thecoatlessprofessor.com/paintr/articles/paintr.html)
  shows how to read a picture, and what each structure looks like.
- [Highlighting
  cells](https://r-pkg.thecoatlessprofessor.com/paintr/articles/highlighting.html)
  is about pointing at rows, at columns, and at values that meet a
  condition.
- [Base graphics and
  ggplot2](https://r-pkg.thecoatlessprofessor.com/paintr/articles/base-vs-ggplot2.html)
  helps you choose between the two, and shows how to arrange and save
  pictures.

paintr was called drawr until another package with that name came to
CRAN.
