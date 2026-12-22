# Converts a correlation matrix to a partial correlation matrix

Converts a correlation matrix to a partial correlation matrix

## Usage

``` r
cor2pcor(R)
```

## Arguments

- R:

  correlation matrix

## Value

Partial correlation matrix

## Examples

``` r
R <- tri2cor(rep(.6, 3), variable_names = LETTERS[1:3])
cor2pcor(R)
#>       A     B     C
#> A 1.000 0.375 0.375
#> B 0.375 1.000 0.375
#> C 0.375 0.375 1.000
```
