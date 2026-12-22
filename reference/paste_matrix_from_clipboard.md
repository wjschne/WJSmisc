# Paste matrix code from clipboard

Paste matrix code from clipboard

## Usage

``` r
paste_matrix_from_clipboard(digits = 2, as_matrix = TRUE)
```

## Arguments

- digits:

  Number of decimals to round to

- as_matrix:

  Convert to a matrix? If `FALSE`, the code makes a tibble.

## Value

The inserted code, invisibly. Called for its side effect of inserting
the code at the cursor in RStudio.

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs RStudio, the clipr, readr, and rstudioapi packages, and a table
# copied to the clipboard (e.g., cells from Excel, with row names in the
# first column). Inserts code that rebuilds the table at the cursor. Also
# available as an RStudio addin.
paste_matrix_from_clipboard(digits = 2)
} # }
```
