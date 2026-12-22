# Formatting Numbers

R has great formatting functions like `format` and `formatC`. I find
[`scales::number`](https://scales.r-lib.org/reference/number.html) to be
particularly useful. However, I often have particular preferences that I
do not want to keep specifying every time I need to format a number.

## Formatting probabilities

The `prob_label` function formats probabilities according to my
preferences:

1.  0 is `0` unless `round_zero_one` is `FALSE`.
2.  1 is `1` unless `round_zero_one` is `FALSE`.
3.  Other probabilities are rounded to the nearest .01 with the leading
    zero removed.

I use this function more than any other in WJSmisc

``` r

library(WJSmisc)
library(tibble)

p <- c(0,.0012, .025, .0994, .09951, .5, .99, .994, .99952, 1)
prob_label(p)
#>  [1] "0"    ".00"  ".02"  ".10"  ".10"  ".50"  ".99"  ".99"  "1.00" "1"
```

Setting the `digits` argument to 2 will round to 2 significant digits
with the exception that probabilities near 1 are rounded to the first
number that is not 9.

``` r

prob_label(c(.00122, .0122, .122, .99112, .999112), digits = 2)
#> [1] ".0012" ".012"  ".12"   ".991"  ".9991"
```

## Formatting percentiles

I like to round percentiles to nearest integer unless they are close to
0 or 100.

``` r

tibble(z_scores = -4:4,
       proportions = pnorm(z_scores),
       percentiles = proportion2percentile(
         proportions, 
         add_percent_character = TRUE)
       )
#> # A tibble: 9 × 3
#>   z_scores proportions percentiles
#>      <int>       <dbl> <chr>      
#> 1       -4   0.0000317 .003%      
#> 2       -3   0.00135   .1%        
#> 3       -2   0.0228    2%         
#> 4       -1   0.159     16%        
#> 5        0   0.5       50%        
#> 6        1   0.841     84%        
#> 7        2   0.977     98%        
#> 8        3   0.999     99.9%      
#> 9        4   1.000     99.997%
```

## Remove leading zeroes

For numbers between -1 and 1, leading zeroes are removed.

``` r

remove_leading_zero(c(-2, -0.051, 0.05, 2))
#> [1] "-2.00" "-.05"  ".05"   "2.00"
```
