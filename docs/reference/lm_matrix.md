# Regression from correlation matrix

Regression from correlation matrix

## Usage

``` r
lm_matrix(R, ind, dep)
```

## Arguments

- R:

  correlation matrix

- ind:

  Independent variables: names or column numbers

- dep:

  Dependent variable: a name or column number

## Value

list of coefficients and R2

## Examples

``` r
R <- matrix(c( 1, .5, .4,
              .5,  1, .3,
              .4, .3,  1),
            nrow = 3,
            dimnames = list(c("achievement", "iq", "motivation"),
                            c("achievement", "iq", "motivation")))
lm_matrix(R, ind = c("iq", "motivation"), dep = "achievement")
#> $b
#>            achievement
#> iq           0.4175824
#> motivation   0.2747253
#> 
#> $R2
#> [1] 0.3186813
#> 
#> $sr2
#>            achievement
#> iq          0.15868132
#> motivation  0.06868132
#> 
```
