# Convert a LaTeX math formula to an SVG object

Typesets a LaTeX math formula on this computer and converts it to SVG,
with every character drawn as an SVG `<path>`, so the result looks the
same without any fonts installed.

## Usage

``` r
eqn2svg(eqn, preview = TRUE)
```

## Arguments

- eqn:

  The LaTeX math formula, without dollar signs (e.g.,
  `"z = \\frac{X - \\mu}{\\sigma}"`).

- preview:

  Should a preview of the formula be shown? By default this is `TRUE`.
  The preview needs the htmltools package.

## Value

A length 1 character vector containing the `<svg>` element.

## Details

The formula is typeset in display style (`\displaystyle`) with the
amsmath and amssymb packages, by `latex` (in a `standalone` document),
and converted with `dvisvgm --no-fonts --exact-bbox`. Both programs come
with TinyTeX
([`tinytex::install_tinytex()`](https://rdrr.io/pkg/tinytex/man/install_tinytex.html)),
MiKTeX, and TeX Live, and must be on the PATH. Nothing is sent over the
internet.

The result is a single `<svg>` element (without an XML declaration) with
`xmlns`, `width` and `height` in points (pt), a `viewBox` fitted to the
formula, and `fill='currentColor'`, so the formula takes the color of
the text around it.

Earlier versions sent the formula to a web service (math.vercel.app),
which now blocks requests from R.

## Examples

``` r
# Needs latex and dvisvgm (e.g., from TinyTeX)
if (nzchar(Sys.which("latex")) && nzchar(Sys.which("dvisvgm"))) {
  # z-score formula
  z_score <- eqn2svg(r"(z=\frac{X-\mu}{\sigma})", preview = FALSE)
  cat(substr(z_score, 1, 80))
}
#> <svg fill='currentColor' version='1.1' xmlns='http://www.w3.org/2000/svg' xmlns:
```
