# Convert ggplot theme font size to geom_text size

Convert ggplot theme font size to geom_text size

## Usage

``` r
ggtext_size(base_size, ratio = 0.8)
```

## Arguments

- base_size:

  Font size of the theme in points

- ratio:

  Ratio of the text size to the theme's font size. By default .8, so
  that the text is the same size as ggplot2's axis labels.

## Value

numeric vector

## Examples

``` r

ggtext_size(16)
#> [1] 4.498685
```
