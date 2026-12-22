# ggplot of parallel analysis from the psych package

ggplot of parallel analysis from the psych package

## Usage

``` r
parallel_analysis(
  d,
  fm = "pa",
  factor_based = TRUE,
  vcolors = c("firebrick", "royalblue"),
  font_family = "sans",
  ...
)
```

## Arguments

- d:

  data to be analyzed

- fm:

  factor method passed to psych::fa.parallel

- factor_based:

  TRUE is factor-based and FALSE is principal component-based

- vcolors:

  vector of 2 colors for lines

- font_family:

  Name of font

- ...:

  parameters passed to psych::fa.parallel

## Value

A ggplot object comparing the observed eigenvalues with those from
simulated data, titled with the suggested number of factors or
components.

## Details

The number of factors (or components) comes from
[`psych::fa.parallel()`](https://rdrr.io/pkg/psych/man/fa.parallel.html).
It counts the observed eigenvalues, from the first, that are above the
95th percentile of the simulated eigenvalues (set with `quant`). The
line for simulated data shows their mean, which is lower, so observed
eigenvalues after the last suggested factor can still be above the line.

## Examples

``` r
d <- psych::bfi[,1:25]
parallel_analysis(d)
```
