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

  matrix of latex colors for matrix cells

- color_rownames:

  vector of latex colors for row names

- color_colnames:

  vector of latex colors for column names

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
