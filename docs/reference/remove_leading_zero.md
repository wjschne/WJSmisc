# Remove leading zero from numbers

Remove leading zero from numbers

## Usage

``` r
remove_leading_zero(x, digits = 2, ...)
```

## Arguments

- x:

  Vector of numbers

- digits:

  Number of decimals to show

- ...:

  Additional arguments passed to
  [`formatC()`](https://rdrr.io/r/base/formatc.html)

## Value

vector of characters, with missing values kept as `NA`

## Examples

``` r
remove_leading_zero(c(0.5,-0.2))
#> [1] ".50"  "-.20"
```
