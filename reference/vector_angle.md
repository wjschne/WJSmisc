# Compute the angle of a vector

Compute the angle of a vector

## Usage

``` r
vector_angle(x, origin = c(0, 0), degrees = FALSE, allow_negative = FALSE)
```

## Arguments

- x:

  A length-2 vector: the point whose angle is wanted

- origin:

  A length-2 vector: the point from which the angle is measured

- degrees:

  Return the angle in degrees instead of radians?

- allow_negative:

  Return an angle between -pi and pi (-180 and 180 degrees)? If `FALSE`,
  it is between 0 and 2 \* pi (0 and 360 degrees).

## Value

A length-1 vector

## Examples

``` r
vector_angle(c(1,1))
#> [1] 0.7853982
vector_angle(c(1,1), degrees = TRUE)
#> [1] 45
```
