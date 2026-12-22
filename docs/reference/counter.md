# Create a counter that increments by 1

Create a counter that increments by 1

## Usage

``` r
counter(x = "main", reset = FALSE, start = 1L)
```

## Arguments

- x:

  name of counter

- reset:

  reset counter to start value (defaults to 1)

- start:

  starting value

## Value

numeric

## Examples

``` r
# Default counter is called "main"
counter()
#> [1] 1
counter()
#> [1] 2
# Doing this is the same as counter()
counter("main")
#> [1] 3
# Reset main counter
counter(reset = TRUE)
#> [1] 1
counter()
#> [1] 2
# Reset main counter starting at 10
counter(reset = TRUE, start = 10)
#> [1] 10
counter()
#> [1] 11
# Create a different counter
counter("other_counter")
#> [1] 1
counter("other_counter")
#> [1] 2
counter("other_counter", reset = TRUE)
#> [1] 1
counter("other_counter")
#> [1] 2
# Default counter unaffected by new counter
counter()
#> [1] 12
```
