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

  character

- sep:

  separator defaults to "\_"

- prefix:

  character prefix

- suffix:

  character suffix

- collapse:

  character parameter passed to paste0

- recycle0:

  parameter passed to paste0

## Value

a character vector, with missing values kept as `NA`. If `collapse` is
supplied, one string, in which they are written as "NA", as in
[`paste0()`](https://rdrr.io/r/base/paste.html).

## Examples

``` r
snake2subscript("x_1")
#> [1] "x<sub>1</sub>"
```
