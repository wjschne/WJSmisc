# Correlation heat plot

Draws a correlation matrix as a heat map with ggplot2, each cell labeled
with its correlation. By default, variables are put in the order of a
hierarchical cluster analysis
([`stats::hclust()`](https://rdrr.io/r/stats/hclust.html) of the
distances between the rows of the correlation matrix), with dendrograms
above and to the right.

## Usage

``` r
cor_heat(
  d,
  variable_names = colnames(d),
  margins = 0.55,
  text_size = 11.4,
  dendrograms = TRUE,
  palette_col = c("firebrick", "white", "royalblue"),
  x_label_angle = 90,
  reorder_vars = TRUE,
  heat_lim = c(-1, 1),
  heat_pal_values = seq(0, 1, 1/(length(palette_col) - 1)),
  ...,
  test_names,
  heat.lim,
  heat.pal.values
)
```

## Arguments

- d:

  A correlation matrix (any symmetric matrix), or raw data (a data
  frame, or a matrix that is not symmetric) to correlate with
  [`stats::cor()`](https://rdrr.io/r/stats/cor.html) using
  pairwise-complete observations

- variable_names:

  Vector of names of variables. By default, the column names of `d`.
  `NULL` leaves the names out.

- margins:

  No longer used: ggplot2 makes room for the labels. Kept so that
  existing calls still work.

- text_size:

  Size of the cell labels and variable names in points. (It was in mm in
  WJSmisc 0.4.0 and earlier; multiply old values by 2.85.)

- dendrograms:

  If TRUE, add dendrograms (only when `reorder_vars` is TRUE)

- palette_col:

  A vector of colors for the heat map, from low to high

- x_label_angle:

  Angle of the x-axis labels in degrees

- reorder_vars:

  If TRUE, reorder variables based on cluster analysis

- heat_lim:

  Vector of the lower and upper bounds on heat map; values outside it
  get the end colors

- heat_pal_values:

  Vector of values from 0 to 1: where on the scale each color in
  `palette_col` falls. By default, they are evenly spaced.

- ...:

  Not used. (These were passed to
  [`superheat::superheat()`](https://rdrr.io/pkg/superheat/man/superheat.html),
  which `cor_heat()` no longer uses; they are ignored with a warning.)

- test_names, heat.lim, heat.pal.values:

  Old names of `variable_names`, `heat_lim`, and `heat_pal_values`;
  still work, with a warning once per session. They must be named in
  full.

## Value

A ggplot object of the heat map, or, with dendrograms, a patchwork
object with the dendrograms above and to the right of it. Like any
ggplot, it is drawn when printed, and can be changed with `&` (e.g.,
`& ggplot2::theme(...)`).

## Examples

``` r
tri2cor(seq(.3,.5, .1), LETTERS[1:3]) |>
  cor_heat()


cor_heat(mtcars[, c("mpg", "cyl", "disp", "hp", "wt")])
```
