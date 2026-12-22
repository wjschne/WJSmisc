# Plot a normal distribution shading below x

Plot a normal distribution shading below x

## Usage

``` r
plot_norm(
  x = 0,
  mu = 0,
  sigma = 1,
  below = TRUE,
  show_proportion = TRUE,
  show_x = TRUE,
  show_param = TRUE,
  text_size = 14,
  font_family = "sans",
  shade_fill = "royalblue"
)

plotnorm(
  x = 0,
  mu = 0,
  sigma = 1,
  below = TRUE,
  show_proportion = TRUE,
  show_x = TRUE,
  show_param = TRUE,
  text_size = 14,
  font_family = "sans",
  shade_fill = "royalblue"
)
```

## Arguments

- x:

  Number at which to divide the normal distribution

- mu:

  mean of normal distribution

- sigma:

  standard deviation of normal distribution

- below:

  If TRUE, shade lower portion of normal distribution

- show_proportion:

  If TRUE, display proportions

- show_x:

  If TRUE, display x value

- show_param:

  If TRUE, display mean and standard deviation

- text_size:

  Base text size in points

- font_family:

  Font family

- shade_fill:

  Color of shaded region

## Value

A ggplot object of the normal curve with the region below (or above) `x`
shaded.

## Details

`plotnorm()` is the old name of `plot_norm()`. It still works, with a
warning once per session.

## Examples

``` r
plot_norm(90, 100, 15)
```
