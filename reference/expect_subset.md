# Test if all the elements of one vector are a subset of another

Test if all the elements of one vector are a subset of another

## Usage

``` r
expect_subset(part, whole)
```

## Arguments

- part:

  a vector that should be a subset of the whole

- whole:

  a vector

## Value

if successful, an empty vector, if not, an failure message

## Details

Needs the testthat package, which WJSmisc suggests but does not install.

## Examples

``` r
if (requireNamespace("testthat", quietly = TRUE)) {
  testthat::test_that("is a subset", expect_subset(1:3, 1:10))
}
#> Test passed with 1 success 🥇.
```
