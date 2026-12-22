# Make latex array

Make latex array

## Usage

``` r
latex_array(
  M,
  left = "",
  right = "",
  env = "array",
  include_names = TRUE,
  align = NULL,
  lines = TRUE
)

latexarray(
  M,
  left = "",
  right = "",
  env = "array",
  includenames = TRUE,
  align = NULL,
  lines = TRUE
)
```

## Arguments

- M:

  A matrix or data frame

- left:

  Left delimiter: "(", "\[", "\|", or "" or `NULL` for none

- right:

  Right delimiter: ")", "\]", "\|", or "" or `NULL` for none

- env:

  LaTeX environment. `NULL` leaves out the environment and the
  delimiters, giving only the rows.

- include_names:

  Include column and row names?

- align:

  Column alignment, such as "r\|cc". `NULL` works it out: columns are
  centered ("ccc" for three columns), and if there are row names, they
  are right-aligned and separated by a vertical line ("r\|ccc").

- lines:

  Include lines separating the column and row names?

- includenames:

  Old name of `include_names`.

## Value

character string

## Details

`latexarray()` is the old name of `latex_array()`. It still works, with
a warning once per session.

## Examples

``` r
M <- diag(3)
colnames(M) <- LETTERS[1:3]
rownames(M) <- LETTERS[1:3]
latex_array(M)
#> [1] "\\begin{array}{r|ccc}\n & A & B & C\\\\\n\\hline A & 1 & 0 & 0\\\\\nB & 0 & 1 & 0\\\\\nC & 0 & 0 & 1\n\\end{array}"
```
