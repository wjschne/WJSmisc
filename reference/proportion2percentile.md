# Rounds proportions to significant digits both near 0 and 1, then converts to percentiles

Rounds proportions to significant digits both near 0 and 1, then
converts to percentiles

## Usage

``` r
proportion2percentile(
  p,
  digits = 2,
  remove_leading_zero = TRUE,
  add_percent_character = FALSE
)
```

## Arguments

- p:

  probability

- digits:

  Number of digits to show, as in
  [`proportion_round()`](https://wjschne.github.io/WJSmisc/reference/proportion_round.md)

- remove_leading_zero:

  If TRUE, remove leading zero

- add_percent_character:

  If TRUE, add percent character

## Value

character vector, with missing values kept as `NA`

## Examples

``` r
proportion2percentile(0.011111)
#> [1] "1"
```
