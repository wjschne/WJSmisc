# A wrapper for ggtext::geom_richtext

A wrapper for ggtext::geom_richtext

## Usage

``` r
geom_richlabel(
  mapping,
  label.margin = unit(2, "mm"),
  label.padding = unit(0.5, "mm"),
  label.color = NA,
  fill = "white",
  text_size = 12,
  ...
)
```

## Arguments

- mapping:

  Aesthetic mapping made with
  [`ggplot2::aes()`](https://ggplot2.tidyverse.org/reference/aes.html)

- label.margin:

  Space around the label, as a
  [`ggplot2::unit()`](https://rdrr.io/r/grid/unit.html)

- label.padding:

  Space between the text and the edge of the label, as a
  [`ggplot2::unit()`](https://rdrr.io/r/grid/unit.html)

- label.color:

  Color of the label's border. `NA` draws no border.

- fill:

  Color of the label's background

- text_size:

  Font size of the plot's theme in points. The label is drawn at 80% of
  it, the size of ggplot2's axis labels (see
  [`ggtext_size()`](https://wjschne.github.io/WJSmisc/reference/ggtext_size.md)).

- ...:

  Additional arguments passed to
  [`ggtext::geom_richtext()`](https://wilkelab.org/ggtext/reference/geom_richtext.html)

## Value

ggtext::geom_richtext

## Examples

``` r
library(ggplot2)
tibble::tibble(x = seq(4), y = x, l = LETTERS[x]) |>
  ggplot(aes(x,y)) +
  geom_point() +
  geom_richlabel(aes(label = l), hjust = 0) +
  theme_minimal()
```
