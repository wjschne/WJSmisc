# Correlations

## Load packages

``` r

library(WJSmisc)
library(ggplot2)
```

## Creating a correlation matrix from the lower triangle

A quick way to specify a correlation matrix is to list the correlations
of the lower triangle, starting with the uppermost correlation on the
left going down. For a *k* by *k* matrix, the number of unique elements
is

``` math
\frac{k(k-1)}{2}
```

``` r

# 3 by 3 matrix
tri2cor(c(.2,.3,.4))
#>      [,1] [,2] [,3]
#> [1,]  1.0  0.2  0.3
#> [2,]  0.2  1.0  0.4
#> [3,]  0.3  0.4  1.0

# Setting variable names
tri2cor(.5, variable_names = c("A", "B"))
#>     A   B
#> A 1.0 0.5
#> B 0.5 1.0
```

## Formatting correlations

I like to round correlations to the nearest .01 with leading zeroes
removed. The diagonals are just 1s.

``` r

tri2cor(c(.4,.5,.66544), 
        variable_names = LETTERS[1:3]) %>% 
  cor_text() 
#>   A     B     C    
#> A "1"   ".40" ".50"
#> B ".40" "1"   ".67"
#> C ".50" ".67" "1"
```

If any correlation in the matrix is negative, the positive correlations
get a leading space (to make the correlations easier to align in a plot
or table).

``` r

tri2cor(c(.4,-.5,.66544), variable_names = LETTERS[1:3]) %>% 
  cor_text() 
#>   A      B      C     
#> A "1"    " .40" "-.50"
#> B " .40" "1"    " .67"
#> C "-.50" " .67" "1"
```

## Convert correlations to partial correlations

I am far from the first to create this function, but I can never
remember where the other ones are.

``` r

R <- tri2cor(c(.2,.3,.4))
R
#>      [,1] [,2] [,3]
#> [1,]  1.0  0.2  0.3
#> [2,]  0.2  1.0  0.4
#> [3,]  0.3  0.4  1.0
cor2pcor(R)
#>           [,1]      [,2]      [,3]
#> [1,] 1.0000000 0.0915018 0.2449895
#> [2,] 0.0915018 1.0000000 0.3637664
#> [3,] 0.2449895 0.3637664 1.0000000
#>       [,1]  [,2]  [,3]
#> [1,] 1.000 0.375 0.375
#> [2,] 0.375 1.000 0.375
#> [3,] 0.375 0.375 1.000
```

## Correlation heat maps

``` r


library(simstandard)
model <- "
A =~ 0.71 * A_1 + 0.91 * A_2 + 0.85 * A_3
B =~ 0.65 * B_1 + 0.90 * B_2 + 0.75 * B_3
A ~~ -0.2 * B
"

d <- sim_standardized(
  model, 
  latent = FALSE, 
  error = FALSE)

cor_heat(d, margins = 0.1)
```

![](Correlations_files/figure-html/unnamed-chunk-6-1.png)

## Correlation Ellipse

``` r

cor_ellipse(0.75) %>% 
  ggplot(aes(x,y)) + 
  geom_polygon(alpha = 0.5) + 
  coord_fixed()
```

![](Correlations_files/figure-html/unnamed-chunk-7-1.png)

Split at x = 1

``` r

cor_ellipse(0.75, split_x = 1) %>% 
  ggplot(aes(x,y)) + 
  geom_polygon(aes(fill = group), alpha = 0.5) + 
  coord_fixed()
```

![](Correlations_files/figure-html/unnamed-chunk-8-1.png)

Split at x = -1 and y = 0

``` r

cor_ellipse(0.75, split_x = -1, split_y = 0) %>% 
  ggplot(aes(x,y)) + 
  geom_polygon(aes(fill = group), alpha = 0.5) + 
  coord_fixed()
```

![](Correlations_files/figure-html/unnamed-chunk-9-1.png)
