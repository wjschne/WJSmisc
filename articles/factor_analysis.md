# Factor Analysis

### Load packages

``` r

library(WJSmisc)
library(GPArotation)
library(psych)
library(simstandard)
```

### Create fake data with the specified structure

``` r

model <- "
A =~ 0.75 * A_1 + 0.90 * A_2 + 0.85 * A_3
B =~ 0.65 * B_1 + 0.85 * B_2 + 0.75 * B_3
A ~~ 0.7 * B
"

d <- sim_standardized(
  model, 
  latent = FALSE, 
  error = FALSE)
```

## Display correlations

``` r

cor_heat(d, margins = 0.1)
```

![](factor_analysis_files/figure-html/unnamed-chunk-3-1.png)

### Parallel Analysis Plot

You can do parallel analysis with principal components (PCA) or with
factor analysis (FA). FA parallel analysis tends to be more accurate
with highly correlated factors, and PCA parallel analysis is better for
data with uncorrelated factors. For example, in the current model, we
know that there are 2 factors that correlate at .70. However, when we
run psych::fa.parallel, we see that PCA parallel analysis estimates that
there is 1 component. FA parallel knows better:

``` r

fa.parallel(d) 
```

![](factor_analysis_files/figure-html/unnamed-chunk-4-1.png)

    #> Parallel analysis suggests that the number of factors =  2  and the number of components =  1

``` r

parallel_analysis(d)
```

![](factor_analysis_files/figure-html/unnamed-chunk-5-1.png)

### Factor Analysis Loading Plot

``` r

fa(d, nfactors = 2, fm = "pa") %>% 
  plot_loading(factor_names = c("A", "B"))
```

![](factor_analysis_files/figure-html/unnamed-chunk-6-1.png)
