# Create a counter that increments by 1

Counts last until the R session ends. They are kept inside WJSmisc, so
clearing the workspace does not reset them; use `reset = TRUE`.

## Usage

``` r
counter(x = "main", reset = FALSE, start = 1L)
```

## Arguments

- x:

  Name of the counter

- reset:

  Reset the counter to `start`?

- start:

  Starting value

## Value

The counter's new value: `start` the first time and after a reset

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
