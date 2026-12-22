# Create unique combinations of vectors

Create unique combinations of vectors

## Usage

``` r
cross_vectors(..., sep = "_")
```

## Arguments

- ...:

  vectors

- sep:

  Text to put between the values

## Value

A character vector

## Examples

``` r
cross_vectors(c("a", "b"), c(1,2))
#> [1] "a_1" "a_2" "b_1" "b_2"
```
