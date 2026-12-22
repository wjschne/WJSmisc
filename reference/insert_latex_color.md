# Insert latex colors into a matrix

Insert latex colors into a matrix

## Usage

``` r
insert_latex_color(
  M,
  color_cells,
  color_rownames = NULL,
  color_colnames = NULL,
  m
)
```

## Arguments

- M:

  matrix of values

- color_cells:

  Matrix of LaTeX colors for the cells (`NA` for none), or one color for
  all

- color_rownames:

  Vector of LaTeX colors for the row names (`NA` for none), or one color
  for all. `NULL` does not color them.

- color_colnames:

  Vector of LaTeX colors for the column names (`NA` for none), or one
  color for all. `NULL` does not color them.

- m:

  Old name of `M`; still works, with a warning once per session.

## Value

matrix

## Examples

``` r
# A matrix of zeros
M <- matrix(0, nrow = 2, ncol = 2)

# A matrix of NA values the same size as M
latex_colors <- M * NA

# Make the top row red
latex_colors[1,] <- "red"

# Insert colors into M
insert_latex_color(M, latex_colors)
#>      [,1]              [,2]             
#> [1,] "\\color{red}{0}" "\\color{red}{0}"
#> [2,] "0"               "0"              
```
