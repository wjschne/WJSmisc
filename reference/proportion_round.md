# Rounds proportions to significant digits both near 0 and 1

Rounds proportions to significant digits both near 0 and 1

## Usage

``` r
proportion_round(p, digits = 2)
```

## Arguments

- p:

  Numeric vector of probabilities

- digits:

  Number of decimals to round to. Values near 0 or 1 keep more.

## Value

numeric vector

## Examples

``` r
proportion_round(0.01111)
#> [1] 0.01
```
