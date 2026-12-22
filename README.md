
<!-- README.md is generated from README.Rmd. Please edit that file -->

# WJSmisc

<!-- badges: start -->
<!-- badges: end -->

The WJSmisc package is a set of functions I find convenient to have
readily available to me. If they are useful to you, I am happy.

## Installation

You can install the development version from
[GitHub](https://github.com/) with:

``` r
# install.packages("remotes")
remotes::install_github("wjschne/WJSmisc")
```

# List open times from your calendar

When someone asks when I am free, `availability` turns one or more
iCalendar (`.ics`) calendars into text I can paste into an email. This
example uses a sample calendar that comes with the package, with 15
minutes kept free around each meeting and lunch never offered.

``` r
library(WJSmisc)
ics <- system.file("extdata", "sample.ics", package = "WJSmisc")
availability(ics, 
             start_date = Sys.Date() + 1, 
             buffer = 15, 
             protect = "12:00-13:00")
#> Wednesday, Dec 23: 9:45 am–12:00 pm, 1:00–5:00 pm
#> Thursday, Dec 24: 9:45 am–12:00 pm, 2:45–5:00 pm
#> Friday, Dec 25: 9:45 am–12:00 pm, 1:00–5:00 pm
#> (All times Eastern)
```

To use your own calendar, give `availability` its `.ics` file or link.
The help page (`?availability`) shows how to save the link and your
preferred settings so that `availability()` works on its own. Holidays
are offered as open unless they are on your calendar or listed in
`skip_dates`.

# Plot area under normal curve

I often need to create a normal distribution with a shaded region below
a point.

``` r
library(WJSmisc)
library(tidyverse)
plot_norm(95, mu = 100, sigma = 15)
```

<img src="man/figures/README-example-1.png" alt="" width="100%" />

# z-score

Like the `scale` function except that it returns a plain vector instead
of a matrix with attributes. It can also return z-scores based on a
user-specified means and standard deviations.

``` r
x <- rnorm(100, mean = 100, sd = 15)

# z-score with sample mean and sample sd
tibble(z = x2z(x)) %>% 
  ggplot(aes(z)) + 
  geom_histogram(bins = 10) + 
  geom_rug()
```

<img src="man/figures/README-unnamed-chunk-2-1.png" alt="" width="100%" />

``` r

# z-score with user-specified population mean and sd
tibble(z = x2z(x, mu = 100, sigma = 15)) %>% 
  ggplot(aes(z)) + 
  geom_histogram(bins = 10) + 
  geom_rug()
```

<img src="man/figures/README-unnamed-chunk-2-2.png" alt="" width="100%" />

``` r

# Will center score at sample mean if sigma = 1
tibble(z = x2z(x, sigma = 1)) %>% 
  ggplot(aes(z)) + 
  geom_histogram(bins = 10) + 
  geom_rug()
```

<img src="man/figures/README-unnamed-chunk-2-3.png" alt="" width="100%" />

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
  geom_segment(aes(x = 0, 
                   y = 0, 
                   xend = x, 
                   yend = y),
               linewidth = .1) +
  geom_label(aes(label = degrees,
                 hjust = hjust,
                 vjust = vjust),
             label.padding = unit(1, "mm"),
             linewidth = 0) +
  geom_point() + 
  coord_fixed(1, clip = "off") +
  theme_void()
```

<img src="man/figures/README-unnamed-chunk-3-1.png" alt="" width="100%" />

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
ggplot(aes(x, y)) +
  geom_point() +
  stat_function(fun = dnorm) +
  geom_label(aes(label = l,
                 hjust = hjust,
                 vjust = vjust),
             linewidth = 0) +
  coord_fixed(plot_ratio, clip = "off") + 
  theme_minimal()
```

<img src="man/figures/README-unnamed-chunk-4-1.png" alt="" width="100%" />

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

<img src="man/figures/README-unnamed-chunk-5-1.png" alt="" width="100%" />

# Splitting y-axis labels into roughly equal segments

For long text labels on the y-axis, splitting them into roughly equal
segments can look better. Fuller explanation
[here](https://wjschne.github.io/posts/splitting-sentence-texts-into-roughly-equal-segments/).

``` r
myfont <- "Roboto Condensed"
mycolors <- viridis::viridis(n = 6, begin = .2, end = .8) |> tinter::lighten(.5)
mytextsize <- 17
mytext <- "gray60"
tibble(
  Item = c(
    "When you drink coffee, do you prefer darker roasts?",
    "Is pumpernickel the best bread?",
    "Do you like dark chocolate more than you like milk chocolate?",
    "Are black olives better than green olives?",
    "Do you enjoy the taste of prunes more than can be prudently admitted aloud?",
    "Is black licorice the secret to a happy life?"
  ),
  Percentage = c(45, 4, 37, 84, 2, 3)
) |>
  mutate(Item = fct_reorder(Item, Percentage)) |>
  ggplot(aes(Percentage, Item)) +
  geom_col(aes(fill = factor(Percentage))) +
  geom_richlabel(
    aes(
      label = paste0(Percentage, "%"),
      color = factor(Percentage)
    ),
    hjust = 0,
    fill = "black",
    text_size = mytextsize,
    family = myfont
  ) +
  labs(y = NULL, caption = "Note: These numbers were made up for illustrative purposes.", title = "Splitting Y-axis labels with str_wrap_equal") +
  theme_minimal(base_size = mytextsize, base_family = myfont) +
  scale_x_continuous(
    "Percent Yes",
    limits = c(0, 100),
    breaks = NULL,
    expand = expansion(mult = c(0, .2))
  ) +
  scale_fill_manual(values = mycolors) +
  scale_color_manual(values = mycolors) +
  theme(
    plot.title.position = "plot",
    plot.background = element_rect("black"),
    plot.title = element_text(colour = mytext),
    plot.caption = element_text(color = "gray40"),
    legend.position = "none",
    axis.title = element_text(color = mytext),
    panel.grid.major.y = element_blank(),
    axis.text = element_text(color = mycolors)
  ) +
  scale_y_discrete(labels = \(x) str_wrap_equal(x, max_width = 30))
```

<img src="man/figures/README-unnamed-chunk-6-1.png" alt="" width="100%" />

# Random beta distributions with specific means and standard deviations.

Sometimes I need random variables with values between 0 and 1. To get a
beta distribution that I want, there is less trial-and-error if I
specify the mean and standard deviation rather than 2 shape parameters.
Note that not all combinations of means and standard deviations are
possible.

``` r
tibble(x = rbeta_ms(10000, .7, .1)) %>% 
  ggplot(aes(x)) +
  geom_histogram(bins = 30) +
  coord_cartesian(xlim = c(0, 1))
```

<img src="man/figures/README-unnamed-chunk-7-1.png" alt="" width="100%" />

# Every combination of 2 or more vectors

``` r
cross_vectors(c("a", "b"), 
              c("x", "y"),
              c(1,2), 
              sep = "_")
#> [1] "a_x_1" "a_x_2" "a_y_1" "a_y_2" "b_x_1" "b_x_2" "b_y_1" "b_y_2"
```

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
