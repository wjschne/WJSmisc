# Save a ggplot as an SVG file

Saves the last plot as a .pdf file with
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html),
then converts it to .svg with
[`pdf2svg()`](https://wjschne.github.io/WJSmisc/reference/pdf2svg.md).
Must have the [pdf2svg](https://github.com/dawbarton/pdf2svg) program
installed.

## Usage

``` r
ggsvg(f, width = 6.5, height = 6.5, ...)
```

## Arguments

- f:

  Filename of the svg file. Omit the ".svg" at the end.

- width:

  width passed to ggplot2::ggsave

- height:

  height passed to ggplot2::ggsave

- ...:

  Additional parameters passed to ggplot2::ggsave

## Value

Called for its side effects: writes `f.pdf` and `f.svg` and opens the
svg file. Nothing useful is returned.

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs the pdf2svg program; writes scatter.pdf and scatter.svg
library(ggplot2)
ggplot(mtcars, aes(wt, mpg)) + geom_point()
ggsvg("scatter", width = 4, height = 3)
} # }
```
