# Convert a PDF file to SVG

Converts a .pdf file to an .svg file with the same name. Must have the
[pdf2svg](https://github.com/dawbarton/pdf2svg) program installed.

## Usage

``` r
pdf2svg(f)
```

## Arguments

- f:

  Filename of the pdf file. Omit the ".pdf" at the end.

## Value

Called for its side effect of writing `f.svg`. Invisibly returns the
exit status of the pdf2svg command (`0` means success).

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs the pdf2svg program; converts figure.pdf to figure.svg
pdf2svg("figure")
} # }
```
