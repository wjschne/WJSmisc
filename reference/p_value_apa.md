# APA p-value rounding

Formats p-values in APA style: no leading zero, `digits` decimals for
most values, `max_digits` decimals for small ones, and `"<.001"` (for
`max_digits = 3`) for smaller ones still.

## Usage

``` r
p_value_apa(p, inline = FALSE, digits = 2, max_digits = 3, alpha = 0.05)

pvalueAPA(p, inline = FALSE, mindigits = 2, maxdigits = 3)
```

## Arguments

- p:

  numeric vector of probabilities, from 0 to 1 (`NA` gives `NA`)

- inline:

  Return LaTeX math for inline R Markdown, such as `"$p=.02$"`?

- digits:

  decimals shown for most p-values

- max_digits:

  decimals shown for p-values too small to show with `digits` (and for
  those near `alpha`); smaller ones are shown as `"<.001"` (for
  `max_digits = 3`)

- alpha:

  significance level whose side should not be hidden by rounding; `NULL`
  turns this off

- mindigits:

  Old name of `digits`.

- maxdigits:

  Old name of `max_digits`.

## Value

A character vector the same length as `p`.

## Details

A p-value that would round to `alpha` with `digits` decimals, or to the
other side of `alpha`, gets `max_digits` decimals, so that the reported
value does not hide which side of `alpha` it is on: with the defaults,
.049 is shown as `".049"` rather than `".05"`, and .052 as `".052"`.
Only values from about .045 to .055 are affected.

`pvalueAPA()` is the old name of `p_value_apa()`, and `mindigits` and
`maxdigits` are the old names of `digits` and `max_digits`. They still
work, with a warning once per session.

## Examples

``` r
p_value_apa(0.01111)
#> [1] ".01"
p_value_apa(c(.5, .049, .051, .0004))
#> [1] ".50"   ".049"  ".051"  "<.001"
p_value_apa(.049, inline = TRUE)
#> [1] "$p=.049$"
```
