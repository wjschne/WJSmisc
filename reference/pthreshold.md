# Probability a true score will be below a threshold

Probability a true score will be below a threshold

## Usage

``` r
pthreshold(x, threshold, rxx, mu = 0, sigma = 1)
```

## Arguments

- x:

  Observed score

- threshold:

  Score with which to compare the true score

- rxx:

  Reliability coefficient from 0 to 1

- mu:

  Population mean

- sigma:

  Population standard deviation

## Value

probability

## Examples

``` r
pthreshold(x = .5, threshold = 1, rxx = 0.9)
#> [1] 0.9666235
```
