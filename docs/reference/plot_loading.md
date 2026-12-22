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

  output of a factor analysis from the psych::fa function

- font_family:

  Name of font

- text_size:

  Size of font

- loading_text_size:

  size of loading font,

- factor_names:

  names of the factors, in the order of the columns of `f$loadings`
  (which psych may reorder, e.g., MR2, MR1, MR3). By default, the names
  of those columns.

- nudge_loadings:

  nudge loadings on x dimension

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
  fit <- psych::fa(psych::bfi[,1:25], nfactors = 5)
  plot_loading(fit)
}
```
