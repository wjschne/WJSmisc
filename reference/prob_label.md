# Format numeric probabilities as text labels

Format numeric probabilities as text labels

## Usage

``` r
prob_label(
  p,
  accuracy = 0.01,
  digits = NULL,
  max_digits = NULL,
  remove_leading_zero = TRUE,
  round_zero_one = TRUE
)
```

## Arguments

- p:

  Numeric vector of probabilities

- accuracy:

  Value to round to (e.g., .01 for two decimals)

- digits:

  Number of digits to show, with more decimals for values near 0 or 1
  (e.g., .0012 and .9991 when `digits = 2`). Overrides `accuracy`.
  `NULL` uses `accuracy`.

- max_digits:

  Show values as 0 or 1 if they round to 0 or 1 at this many decimals.
  `NULL` does not do so.

- remove_leading_zero:

  Remove the leading zero?

- round_zero_one:

  Show values of exactly 0 and 1 as "0" and "1", without decimals?

## Value

character vector, with missing values kept as `NA`

## Examples

``` r
prob_label(seq(0,1, 0.1))
#>  [1] "0"   ".10" ".20" ".30" ".40" ".50" ".60" ".70" ".80" ".90" "1"  
```
