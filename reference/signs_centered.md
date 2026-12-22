# Centering signed numbers

A wrapper function for the signs::signs function. It adds a space to the
right side of negative numbers so that it appear as if the minus sign
does not affect the number's centering.

## Usage

``` r
signs_centered(x, space = " ", encoding = "UTF-8", ...)
```

## Arguments

- x:

  a numeric vector

- space:

  a character to be added to negative numbers (defaults to a UTF-8
  figure space)

- encoding:

  type of encoding (defaults to UTF-8)

- ...:

  Additional arguments passed to
  [`signs::signs()`](https://benjaminwolfe.github.io/signs/reference/signs.html)

## Value

a vector of numbers converted to characters, with missing values kept as
`NA`

## Details

The labels use a true minus sign (U+2212) and, by default, a figure
space (U+2007). Graphics devices that use a single-byte encoding without
these characters, such as `pdf(encoding = "ISOLatin1")`, cannot draw
them. The default devices,
[`grDevices::cairo_pdf()`](https://rdrr.io/r/grDevices/cairo.html), and
the ragg devices can.

## Examples

``` r
signs_centered(c(-2, -1, 0, 1, 2))
#> [1] "−2 " "−1 " "0"   "1"   "2"  

# In these 2 plots, compare the centering of the negative numbers on the
# x-axis
if (interactive()) {
  library(ggplot2)
  d <- data.frame(x = -4:0, y = -4:0)
  print(ggplot(d, aes(x, y)))
  print(ggplot(d, aes(x, y)) +
    scale_x_continuous(labels = signs_centered))
}
```
