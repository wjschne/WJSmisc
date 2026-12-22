# Random beta distribution with specified mean and sd

Random beta distribution with specified mean and sd

## Usage

``` r
rbeta_ms(n = 1, mu = 0.5, sigma = 0.025)
```

## Arguments

- n:

  Number of data points

- mu:

  Mean of the beta distribution, between 0 and 1

- sigma:

  Standard deviation of the beta distribution, no larger than
  `sqrt(mu * (1 - mu))`

## Value

a vector of numeric values

## Examples

``` r
rbeta_ms(n = 5, mu = 0.8, sigma = 0.1)
#> [1] 0.8575033 0.7784647 0.7857138 0.8818989 0.8273042
```
