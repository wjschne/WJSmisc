# Create a plot of factor loadings

Create a plot of factor loadings

## Usage

``` r
plot_loading(
  f,
  font_family = "sans",
  text_size = 14,
  loading_text_size = text_size * 0.8,
  factor_names = colnames(f$loadings),
  nudge_loadings = 0.05,
  font_size
)
```

## Arguments

- f:

  Output of [`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html) or a
  similar psych function

- font_family:

  Font family

- text_size:

  Text size in points

- loading_text_size:

  Size of the loadings and factor correlations in points. By default,
  80% of `text_size`.

- factor_names:

  names of the factors, in the order of the columns of `f$loadings`
  (which psych may reorder, e.g., MR2, MR1, MR3). By default, the names
  of those columns.

- nudge_loadings:

  How far to move the numbers to the right, as a proportion of a
  column's width.

- font_size:

  Old name of `text_size`; still works, with a warning once per session.

## Value

For a model with one factor or an orthogonal rotation (e.g., varimax), a
ggplot object of the loadings. For correlated factors, a patchwork
object with the loadings above the factor correlations.

## Details

Needs the forcats package. Oblique rotations in
[`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html) (including its
default, oblimin) need the GPArotation package.

## Examples

``` r
if (requireNamespace("forcats", quietly = TRUE) &&
    requireNamespace("GPArotation", quietly = TRUE)) {
  fit <- psych::fa(psych::bfi[, 1:10], nfactors = 2)
  plot_loading(fit)
}
```
