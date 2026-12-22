# Draw skewed axes in ggplot2

Draw skewed axes in ggplot2

## Usage

``` r
skewed_axis(
  theta,
  axis_title = NULL,
  draw_ticks = TRUE,
  draw_axis_text = TRUE,
  remove_origin = TRUE,
  tick_height = 0.02,
  lwd = 0.5,
  text_size = 12,
  color = "black",
  font_family = NA,
  mu = 0,
  sigma = 1,
  tick_label_interval = ifelse(sigma%%3 == 0, 3, 2),
  family
)
```

## Arguments

- theta:

  Angle of the axis in radians

- axis_title:

  Title drawn just past the positive end of the axis, at `text_size`. It
  can have markdown (e.g., `"*X*"`). `NULL` draws no title.

- draw_ticks:

  Draw the tick marks?

- draw_axis_text:

  Draw the tick labels?

- remove_origin:

  Leave out the tick mark and label at the mean?

- tick_height:

  How far tick marks extend on each side of the axis, as a proportion of
  `sigma`

- lwd:

  Line width in mm, as in
  [`ggplot2::geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html).
  Tick marks are half as wide.

- text_size:

  Font size of the plot's theme in points. Tick labels are drawn at 80%
  of it, the size of ggplot2's axis labels (see
  [`ggtext_size()`](https://wjschne.github.io/WJSmisc/reference/ggtext_size.md)).

- color:

  Color of the lines and text

- font_family:

  font family (`NA` uses the theme's font)

- mu:

  Mean of the variable

- sigma:

  Standard deviation of the variable

- tick_label_interval:

  Distance between tick labels, in units of the variable

- family:

  Old name of `font_family`; still works, with a warning once per
  session.

## Value

plot

## Examples

``` r
library(ggplot2)
ggplot(data.frame(x = c(0,1), y = c(4,4))) +
  skewed_axis(pi / 2, axis_title = "*Y*") +
  skewed_axis(pi / 4, axis_title = "*Z*") +
  skewed_axis(0, axis_title = "*X*") +
  theme_void() +
  coord_equal()
```
