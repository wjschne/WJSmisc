# Rotate a 2-column matrix

Rotate a 2-column matrix

## Usage

``` r
rotate2dmatrix(x, theta, degrees = FALSE, origin = c(0, 0))
```

## Arguments

- x:

  A 2-column matrix, or a length-2 vector for one point

- theta:

  Angle in radians, or in degrees if `degrees = TRUE`

- degrees:

  Is `theta` in degrees instead of radians?

- origin:

  Point to rotate around: a length-2 vector, or a 2-column matrix with a
  row for each row of `x`

## Value

a rotated 2-column matrix, with the row and column names of `x`

## Examples

``` r
x <- matrix(seq(10), ncol = 2)
rotate2dmatrix(x, pi)
#>      [,1] [,2]
#> [1,]   -1   -6
#> [2,]   -2   -7
#> [3,]   -3   -8
#> [4,]   -4   -9
#> [5,]   -5  -10
```
