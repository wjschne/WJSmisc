# Generate correlation ellipse data

Generate correlation ellipse data

## Usage

``` r
cor_ellipse(
  r = 0,
  mu = c(0, 0),
  sigma = c(1, 1),
  ci = 0.95,
  split_x = NULL,
  split_y = NULL,
  n_points = 10000,
  mean,
  sd,
  p
)
```

## Arguments

- r:

  Correlation coefficient

- mu:

  Vector of 2 means (or 1, used for both)

- sigma:

  Vector of 2 standard deviations (or 1, used for both)

- ci:

  Proportion of data the ellipse covers, between 0 and 1

- split_x:

  Value of x at which to split the ellipse into groups. `NULL` does not
  split it by x.

- split_y:

  Value of y at which to split the ellipse into groups. `NULL` does not
  split it by y.

- n_points:

  Number of points to draw the ellipse with

- mean, sd, p:

  Old names of `mu`, `sigma`, and `ci`; still work, with a warning once
  per session.

## Value

A data frame of points on the ellipse, with columns `x` and `y`. If
`split_x` or `split_y` is given, a character column `group` says which
part of the split ellipse each point belongs to (`"1"` to `"4"`), and
points are added along the split lines so each part can be drawn as its
own polygon.

## Examples

``` r
library(ggplot2)
cor_ellipse(r = .75) |>
  ggplot(aes(x,y)) +
  geom_polygon() +
  coord_equal()

cor_ellipse(r = .75, split_x = 1, split_y = 0) |>
  ggplot(aes(x,y)) +
  geom_polygon(aes(fill = group)) +
  coord_equal()
```
