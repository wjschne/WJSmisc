# Generate a multivariate confidence interval for a set of scores

Generate a multivariate confidence interval for a set of scores

## Usage

``` r
multivariate_ci(
  x,
  rxx,
  mu,
  sigma,
  ci = 0.95,
  variable_names = names(x),
  v_names
)
```

## Arguments

- x:

  Vector of scores

- rxx:

  Vector of reliability coefficients from 0 to 1 (or 1, used for all
  scores)

- mu:

  Vector of means (or 1, used for all scores)

- sigma:

  Covariance matrix of the scores

- ci:

  Confidence level, between 0 and 1

- variable_names:

  Vector of names of the scores. By default, the names of `x`.

- v_names:

  Old name of `variable_names`; still works, with a warning once per
  session.

## Value

data.frame

## Examples

``` r
x_wisc <- c(
  vci = 130,
  vsi = 130,
  fri = 70,
  wmi = 130,
  psi = 130
)
rxx_wisc <- c(
  vci = .92,
  vsi = .92,
  fri = .93,
  wmi = .92,
  psi = .88
  )
# Correlations among the five indexes (lower triangle, by column)
R_wisc <- tri2cor(
  c(.59, .59, .53, .30, .62, .50, .36, .53, .31, .36),
  variable_names = c("vci", "vsi", "fri", "wmi", "psi"))
 multivariate_ci(
   x = x_wisc,
   rxx = rxx_wisc,
   mu = rep(100, 5),
   sigma = R_wisc * 225
 )
#>     score   x  rxx mu_univariate see_univariate mu_multivariate
#> vci   vci 130 0.92         127.6       4.069398       126.69804
#> vsi   vsi 130 0.92         127.6       4.069398       126.11601
#> fri   fri  70 0.93          72.1       3.827205        77.64056
#> wmi   wmi 130 0.92         127.6       4.069398       127.29155
#> psi   psi 130 0.88         126.4       4.874423       127.38539
#>     see_multivariate upper_univariate lower_univariate upper_multivariate
#> vci         3.911922        135.57587        119.62413          134.36526
#> vsi         3.896561        135.57587        119.62413          133.75313
#> fri         3.685405         79.60118         64.59882           84.86382
#> wmi         3.953840        135.57587        119.62413          135.04093
#> psi         4.803025        135.95369        116.84631          136.79915
#>     lower_multivariate
#> vci           119.0308
#> vsi           118.4789
#> fri            70.4173
#> wmi           119.5422
#> psi           117.9716
```
