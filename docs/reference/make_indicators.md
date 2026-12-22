# Make latent variable indicators with rbeta_ms function

Make latent variable indicators with rbeta_ms function

## Usage

``` r
make_indicators(
  latent,
  indicators = NULL,
  mu = 0.8,
  sigma = 0.05,
  k = 3,
  digits = 3
)
```

## Arguments

- latent:

  Name of the latent variable

- indicators:

  Vector of indicator names. `NULL` makes `k` names from `latent` (e.g.,
  g_1, g_2, g_3).

- mu:

  Mean of the standardized coefficients, between 0 and 1

- sigma:

  Standard deviation of the standardized coefficients

- k:

  Number of indicator variables. Not used if `indicators` is given.

- digits:

  Number of decimals in the coefficients

## Value

lavaan code for latent variable assignment

## Examples

``` r
make_indicators("depression", mu = 0.8, sigma = 0.05, k = 4)
#> [1] "depression =~ 0.736 * depression_1 + 0.854 * depression_2 + 0.805 * depression_3 + 0.83 * depression_4"
```
