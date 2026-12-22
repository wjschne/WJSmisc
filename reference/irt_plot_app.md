# IRT Plot Shiny App

Opens a Shiny app that plots item response functions. Needs the shiny
package.

## Usage

``` r
irt_plot_app()
```

## Value

Called to run the app; returns when the app is closed. Nothing useful is
returned.

## Examples

``` r
# Opens the app in a browser
if (interactive() && requireNamespace("shiny", quietly = TRUE)) {
  irt_plot_app()
}
```
