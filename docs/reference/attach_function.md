# Converts the default values of a function's arguments to variables and attaches them to the global environment

Converts the default values of a function's arguments to variables and
attaches them to the global environment

## Usage

``` r
attach_function(f)
```

## Arguments

- f:

  Function

## Value

Attaches function arguments to global environment

## Examples

``` r
my_function <- function(x, y = 2) x + y

# Sets y to 2
attach_function(my_function)
y
#> [1] 2

# Remove y from the global environment
rm(y, envir = globalenv())
```
