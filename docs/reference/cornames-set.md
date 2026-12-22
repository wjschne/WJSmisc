# Name for square arrays like correlation matrices

Name for square arrays like correlation matrices

## Usage

``` r
cornames(x) <- value
```

## Arguments

- x:

  a square array, matrix, or data.frame

- value:

  a vector of names

## Value

a named square array, matrix, or data.frame

## Examples

``` r
R <- tri2cor(.5)
R
#>      [,1] [,2]
#> [1,]  1.0  0.5
#> [2,]  0.5  1.0
cornames(R) <- c("A", "B")
R
#>     A   B
#> A 1.0 0.5
#> B 0.5 1.0
```
