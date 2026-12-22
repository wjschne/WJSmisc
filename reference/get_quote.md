# Retrieve text within a span or div with a named id

Retrieve text within a span or div with a named id

## Usage

``` r
get_quote(id, file, blockquote = TRUE)
```

## Arguments

- id:

  the id string (without \#).

- file:

  Name of the file

- blockquote:

  Return the text as a block quote?

## Value

a character vector of length 1

## Details

See
[here](https://wjschne.github.io/posts/insert-text-from-one-markdown-document-into-another/)
for usage help.

## Examples

``` r
doc <- tempfile(fileext = ".qmd")
writeLines(c(
  "Scores rose by [half a standard deviation]{#gain}.",
  "",
  ":::{#summary}",
  "The intervention helped most",
  "in the first month.",
  ":::"
), doc)

# Text in a span
get_quote("gain", doc, blockquote = FALSE)
#> [1] "half a standard deviation"

# Text in a div, as a block quote
cat(get_quote("summary", doc))
#> 
#> > The intervention helped most
#> > in the first month.
```
