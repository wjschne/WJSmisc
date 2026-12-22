# Convert x to a z-score

Convert x to a z-score

## Usage

``` r
x2z(x, mu = mean(x, na.rm = TRUE), sigma = stats::sd(x, na.rm = TRUE))
```

## Arguments

- x:

  a numeric vector

- mu:

  Mean. By default, the mean of `x`.

- sigma:

  Standard deviation. By default, the standard deviation of `x`.

## Value

A numeric vector of z-scores, the same length as `x`.

## Examples

``` r
x2z(160, mu = 100, sigma = 15)
#> [1] 4
```
