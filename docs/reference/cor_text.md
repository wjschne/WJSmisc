# Format text of a correlation matrix

Format text of a correlation matrix

## Usage

``` r
cor_text(R, digits = 2, remove_leading_zero = TRUE, remove_diagonal = FALSE, r)
```

## Arguments

- R:

  a matrix of correlations

- digits:

  Number of decimals to show

- remove_leading_zero:

  If TRUE, remove leading zero from all correlations

- remove_diagonal:

  If TRUE, remove diagonal of ones

- r:

  Old name of `R`; still works, with a warning once per session.

## Value

a matrix of correlations as text, with missing correlations kept as `NA`

## Examples

``` r
tri2cor(.5, LETTERS[1:2]) |>
  cor_text()
#>   A     B    
#> A "1"   ".50"
#> B ".50" "1"  
```
