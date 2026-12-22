# Convert snake case to subscript

Convert snake case to subscript

## Usage

``` r
snake2subscript(
  x,
  sep = "_",
  prefix = "<sub>",
  suffix = "</sub>",
  collapse = NULL,
  recycle0 = FALSE
)
```

## Arguments

- x:

  Character vector

- sep:

  Separator between the name and its subscript

- prefix:

  Text to put before the subscript

- suffix:

  Text to put after the subscript

- collapse:

  Text with which to join the results into one string, as in
  [`paste0()`](https://rdrr.io/r/base/paste.html). `NULL` keeps them
  separate.

- recycle0:

  Passed to [`paste0()`](https://rdrr.io/r/base/paste.html)

## Value

a character vector, with missing values kept as `NA`. If `collapse` is
supplied, one string, in which they are written as "NA", as in
[`paste0()`](https://rdrr.io/r/base/paste.html).

## Examples

``` r
snake2subscript("x_1")
#> [1] "x<sub>1</sub>"
```
