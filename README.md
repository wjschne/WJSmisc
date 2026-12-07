
<!-- README.md is generated from README.Rmd. Please edit that file -->

# WJSmisc

<!-- badges: start -->
<!-- badges: end -->

The WJSmisc package is set of functions I find convenient to have
readily available to me. If they are useful to you, I am happy.

## Installation

You can install the development version from
[GitHub](https://github.com/) with:

``` r
# install.packages("remotes")
remotes::install_github("wjschne/WJSmisc")
```

# Formatting numeric values

R has great formatting functions like `format` and `formatC`. I find
`scales::number` to be particularly useful. However, I often have
particular preferences that I do not want to keep specifying every time
I need to format a number.

## Formatting probabilities

The `prob_label` function formats probabilities according to my
preferences:

1.  0 is `0` unless `round_zero_one` is `FALSE`.
2.  1 is `1` unless `round_zero_one` is `FALSE`.
3.  Other probabilities are rounded to the nearest .01 with the leading
    zero removed.

I use this function more than any other this package.

``` r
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
       percentiles = proportion2percentile(proportions, 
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
#> 9        4   1.00      99.997%
```

## Remove leading zeroes

For numbers between -1 and 1, leading zeroes are removed.

``` r
remove_leading_zero(c(-2, -0.051, 0.05, 2))
#> [1] "-2.00" "-.05"  ".05"   "2.00"
```

# Correlations

## Lower triangle to correlation matrix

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

<img src="man/figures/README-unnamed-chunk-10-1.png" width="100%" />

## Correlation Ellipse

``` r
cor_ellipse(0.75) %>% 
  ggplot(aes(x,y)) + 
  geom_polygon(alpha = 0.5) + 
  coord_fixed()
```

<img src="man/figures/README-unnamed-chunk-11-1.png" width="100%" />

Split at x = 1

``` r
cor_ellipse(0.75, split_x = 1) %>% 
  ggplot(aes(x,y)) + 
  geom_polygon(aes(fill = group), alpha = 0.5) + 
  coord_fixed()
```

<img src="man/figures/README-unnamed-chunk-12-1.png" width="100%" />

Split at x = -1 and y = 0

``` r
cor_ellipse(0.75, split_x = -1, split_y = 0) %>% 
  ggplot(aes(x,y)) + 
  geom_polygon(aes(fill = group), alpha = 0.5) + 
  coord_fixed()
```

<img src="man/figures/README-unnamed-chunk-13-1.png" width="100%" />

# Parallel Analysis Plot

``` r
parallel_analysis(d)
```

<img src="man/figures/README-unnamed-chunk-14-1.png" width="100%" />

# Factor Analysis Loading Plot

``` r
psych::fa(d, nfactors = 2, fm = "pa") %>% 
  plot_loading(factor_names = c("A", "B"))
```

<img src="man/figures/README-unnamed-chunk-15-1.png" width="100%" />

# Plot area under normal curve

I often need to create a normal distribution with a shaded region below
a point.

``` r
library(WJSmisc)
library(tidyverse)
plotnorm(95, mu = 100, sigma = 15)
```

<img src="man/figures/README-example-1.png" width="100%" />

# Every combination of 2 or more vectors

``` r
cross_vectors(c("a", "b"), 
              c("x", "y"),
              c(1,2), 
              sep = "_")
#> [1] "a_x_1" "a_x_2" "a_y_1" "a_y_2" "b_x_1" "b_x_2" "b_y_1" "b_y_2"
```

# z-score

Like the `scale` function except that it returns a plain vector instead
of a matrix with attributes. It can also return z-scores based on a
user-specified means and standard deviations.

``` r
x <- rnorm(100, mean = 100, sd = 15)

# z-score with sample mean and sample sd
x2z(x) %>% 
  qplot(bins = 10) + 
  geom_rug()
#> Warning: `qplot()` was deprecated in ggplot2 3.4.0.
#> This warning is displayed once every 8 hours.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
```

<img src="man/figures/README-unnamed-chunk-17-1.png" width="100%" />

``` r

# z-score with user-specified population mean and sd
x2z(x, mu = 100, sigma = 15) %>% 
  qplot(bins = 10) + 
  geom_rug()
```

<img src="man/figures/README-unnamed-chunk-17-2.png" width="100%" />

``` r

# Will center score at sample mean if sigma = 1
x2z(x, sigma = 1) %>% 
  qplot(bins = 10) + 
  geom_rug()
```

<img src="man/figures/README-unnamed-chunk-17-3.png" width="100%" />

# Attach function argument defaults to global environment

When debugging a function with many default arguments, it is useful to
assign the default values to the variables in the global environment.

``` r
my_function <- function(x = 1, y = 2) {x + y}
attach_function(my_function)
x
#> [1] 1
y
#> [1] 2
```

# Convert an angle to ggplot2 `hjust` and `vjust` parameters

Control placement of labels with the angular position by converting an
angle to `hjust` and `vjust` parameters.

``` r
tibble(degrees = seq(0, 345, 15),
       radians = degrees * pi / 180,
       x = cos(radians),
       y = sin(radians),
       hjust = angle2hjust(radians),
       vjust = angle2vjust(radians)) %>% 
  ggplot(aes(x, y)) + 
  geom_segment(aes(x = 0, y = 0, xend = x, yend = y), size = .1) +
  geom_label(aes(label = degrees, 
                 hjust = hjust,
                 vjust = vjust),
             label.padding = unit(1, "mm"),
             label.size = 0) + 
  geom_point() + 
  coord_fixed(1, clip = "off") +
  theme_void()
#> Warning: Using `size` aesthetic for lines was deprecated in ggplot2 3.4.0.
#> ℹ Please use `linewidth` instead.
#> This warning is displayed once every 8 hours.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
```

<img src="man/figures/README-unnamed-chunk-19-1.png" width="100%" />

I use these functions to make sure that labels on a curve are
perpendicular to the curve:

``` r
# Small change in x
dx <- .000001
plot_ratio <- 16
tibble(x = seq(-4,4), 
       y = dnorm(x), 
       l = WJSmisc::prob_label(pnorm(x), digits = 2),
       slope = plot_ratio * (dnorm(x + dx) - y) / dx,
       angle = atan(slope) + pi / 2,
       hjust = angle2hjust(angle),
       vjust = angle2vjust(angle)) %>% 
ggplot(aes(x, y, label = l)) +
  geom_point() +
  stat_function(fun = dnorm) +
  geom_label(aes(hjust = hjust,
                 vjust = vjust),
             label.size = 0) + 
  coord_fixed(plot_ratio, clip = "off") + 
  theme_minimal()
#> Warning: The following aesthetics were dropped during statistical transformation: label
#> ℹ This can happen when ggplot fails to infer the correct grouping structure in
#>   the data.
#> ℹ Did you forget to specify a `group` aesthetic or to convert a numerical
#>   variable into a factor?
```

<img src="man/figures/README-unnamed-chunk-20-1.png" width="100%" />

# Random beta distributions with specific means and standard deviations.

Sometimes I need random variables with values between 0 and 1. To get a
beta distribution that I want, there is less trial-and-error if I
specify the mean and standard deviation rather than 2 shape parameters.
Note that not all combinations of means and standard deviations are
possible.

``` r
rbeta_ms(10000, .7, .1) %>% 
  qplot(bins = 30) +
  coord_cartesian(xlim = c(0, 1))
```

<img src="man/figures/README-unnamed-chunk-21-1.png" width="100%" />

# Sizing text in ggplot2

Text size in geom_text and geom_label does not use the same units as the
rest of ggplot2.

I use the `ggtext_size` function so that text from `geom_text` will be
the same size as the axis labels.

``` r
mytextsize <- 24
tibble(x = 1:5, y = x) %>% 
  ggplot(aes(x, y)) + 
  geom_text(aes(label = x), size = ggtext_size(mytextsize)) + 
  theme_gray(base_size = mytextsize) +
  coord_equal()
```

<img src="man/figures/README-unnamed-chunk-22-1.png" width="100%" />

# Splitting y-axis labels into roughly equal segments

For long text labels on the y-axis, splitting them into roughly equal
segments can look better. Fuller explanation
[here](https://wjschne.github.io/posts/splitting-sentence-texts-into-roughly-equal-segments/).

``` r
myfont <- "Roboto Condensed"
mycolors <- viridis::viridis(n = 6, begin = .2, end = .8) |> tinter::lighten(.5)
mytextsize <- 17
mytext <- "gray60"
tibble(Item = c("When you drink coffee, do you prefer darker roasts?",
                     "Is pumpernickel the best bread?",
                     "Do you like dark chocolate more than you like milk chocolate?",
                     "Are black olives better than green olives?",
                     "Do you enjoy the taste of prunes more than can be prudently admitted aloud?",
                     "Is black licorice the secret to a happly life?"),
            Percentage = c(45,4,37, 84,2, 3)) |> 
  mutate(Item = fct_reorder(Item, Percentage)) |> 
  ggplot(aes(Percentage, Item)) + 
  geom_col(aes(fill = factor(Percentage))) + 
  geom_richlabel(aes(label = paste0(Percentage, "%"), 
                     color = factor(Percentage)), 
                 hjust = 0, fill = "black",
                 text_size = mytextsize,
                 family = myfont) +
  labs(y = NULL,
       caption = "Note: These numbers were made up for illustrative purposes.", 
       title = "Splitting Y-axis labels with str_wrap_equal") +
  theme_minimal(base_size = mytextsize, base_family = myfont) +
  scale_x_continuous("Percent Yes", 
                     limits = c(0,100), 
                     breaks = NULL,
                     expand = expansion(mult = c(0,.2))) +
  scale_fill_manual(values = mycolors) +
  scale_color_manual(values = mycolors) +
  theme(plot.title.position = "plot", 
        plot.background = element_rect("black"),
        plot.title = element_text(colour = mytext),
        plot.caption = element_text(color = "gray40"),
        legend.position = "none",
        axis.title = element_text(color = mytext),
        panel.grid.major.y = element_blank(),
        axis.text = element_text(color = mycolors)) +
  scale_y_discrete(labels = \(x) str_wrap_equal(x, max_width = 30))
```

<img src="man/figures/README-unnamed-chunk-23-1.png" width="100%" />
