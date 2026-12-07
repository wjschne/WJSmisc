library(testthat)


test_that("angle2vjust",{
  expect_equal(angle2vjust(0, as_degrees = TRUE), .5)
  expect_equal(angle2hjust(0, as_degrees = TRUE), -.25)
})


test_that("expect_subest", {
  expect_success(expect_subset(1:2, 1:3))
  expect_failure(expect_subset(1:12, 1:3))

})

test_that("eqn2svg encodes the equation and returns the svg lines", {
  requested <- NULL
  local_mocked_bindings(fetch_lines = function(url) {
    requested <<- url
    c("<?xml version=\"1.0\"?>", "<!-- rendered -->",
      "<svg xmlns=\"http://www.w3.org/2000/svg\"><path d=\"M0 0\"/></svg>")
  })
  svg <- eqn2svg(r"(z = \frac{X}{\sigma})", preview = FALSE)
  expect_equal(requested,
               "https://math.vercel.app?from=z%20%3D%20%5Cfrac%7BX%7D%7B%5Csigma%7D")
  expect_length(svg, 1)
  expect_match(svg, "^<svg")
})

test_that("eqn2svg explains when the service gives no svg", {
  local_mocked_bindings(fetch_lines = function(url) {
    c("<!DOCTYPE html>", "<title>Vercel Security Checkpoint</title>")
  })
  expect_error(eqn2svg("x^2", preview = FALSE), "Could not get an SVG")
  local_mocked_bindings(fetch_lines = function(url) {
    stop("cannot open the connection")
  })
  expect_error(eqn2svg("x^2", preview = FALSE), "Could not get an SVG")
})





test_that("prob_label", {
  expect_equal(prob_label(c(.0010, .00123, .010, .09, .091, .4, .6, 0.988, .99, .998, .999, .99986), digits = 2),
               c(".001", ".0012", ".01", ".090", ".091", ".40", ".60", ".99", ".99", ".998", ".999", ".9999"))
})





test_that("rbeta_ms", {
  # mu between 0 and 1
  expect_error(rbeta_ms(mu = 2))
  expect_error(rbeta_ms(mu = 0))
  # sigma less than mu * (1 - mu)
  expect_error(rbeta_ms(sigma = 2))
  # equal mu if sigma = 0
  expect_equal(rbeta_ms(mu = 0.6, sigma = 0), 0.6)
  # between 0 and 1
  expect_true(all(dplyr::between(rbeta_ms(100, mu = 0.6, sigma = 0.2),0,1)))
})

test_that("remove leading zero", {
  expect_equal(remove_leading_zero(0.5, digits = 2), ".50")
  expect_equal(remove_leading_zero(-0.5, digits = 2), "-.50")
  expect_equal(remove_leading_zero(1.5, digits = 2), "1.50")
  expect_equal(remove_leading_zero(0, digits = 2), ".00")
})


test_that("rotate2dmatrix",{
  # x and origin must be numeric
  expect_error(rotate2dmatrix(c("x", "y"), theta = pi),
               regexp = "x must be numeric")
  expect_error(rotate2dmatrix(c(0,1), theta = pi, origin = c("x", "y")),
               regexp = "origin must be numeric")

  # x is vector but not of length 2
  expect_error(rotate2dmatrix(c(0,1,2), theta = pi),
               regexp = "x must be a 2-column matrix or a length-2 vector")
  # x is a matrix but not with 2 columns
  expect_error(rotate2dmatrix(matrix(c(0,1)), theta = pi),
               regexp = "x must be a 2-column matrix or a length-2 vector")


  # origin is a vector but not of length 2
  expect_error(rotate2dmatrix(c(0,1),
                              theta = pi,
                              origin = c(0,1,2)),
               regexp = "origin must be a 2-column matrix or a length-2 vector")
  # origin is a matrix but not with 2 columns
  expect_error(
    rotate2dmatrix(matrix(c(0,1), ncol = 2),
                   theta = pi,
                   origin = matrix(2, nrow = 2, ncol = 1)),
    regexp = "origin must be a 2-column matrix or a length-2 vector")
})


test_that("str_wrap_equal",{
  expect_equal(str_wrap_equal("Split this sentence in half.", max_width = 20), "Split this\nsentence in half.")
})









test_that("signs_centered", expect_equal(signs_centered(-1), "−1 "))

test_that("skewed_axis",{
  expect_no_warning(ggplot(data.frame(x = c(0,1), y = c(4,4))) + skewed_axis(pi / 2))
})


test_that("snake2subscript",{
  expect_error(vector_angle(x = 1), regexp = "x must be a length-2 vector")
  expect_error(vector_angle(x = c(1,2), origin = c(0,1,2)), regexp = "origin must be a length-2 vector")
  expect_equal(vector_angle(x = c(-1,-1), degrees = TRUE), 225)
})

test_that("tri2cor",{
  expect_error(tri2cor(c(.2,.5)), regexp = "Not a square matrix")
  expect_error(tri2cor(.5, variable_names = "A"), regexp = "For a matrix of this size, there should be 2 names, not 1.")
  expect_equal(tri2cor(.5, variable_names = c("A","B")), matrix(c(1,.5,.5,1), 2, dimnames = list(c("A","B"),c("A","B"))))
})

test_that("vector_angle",{
  expect_error(vector_angle(x = 1), regexp = "x must be a length-2 vector")
  expect_error(vector_angle(x = c(1,2), origin = c(0,1,2)), regexp = "origin must be a length-2 vector")
  expect_equal(vector_angle(x = c(-1,-1), degrees = TRUE), 225)
})


test_that("x2z",{
  expect_equal(x2z(160, mu = 100, sigma = 15), 4)
})

test_that("get_quote finds spans and divs in files without cross-references", {
  doc <- withr::local_tempfile(fileext = ".qmd", lines = c(
    "Scores rose by [half a standard deviation]{#gain}.",
    "",
    ":::{#summary}",
    "The intervention helped.",
    ":::"
  ))
  expect_equal(get_quote("gain", doc, blockquote = FALSE),
               "half a standard deviation")
  expect_equal(get_quote("gain", doc), "\n> half a standard deviation")
  expect_match(get_quote("summary", doc), "> The intervention helped.",
               fixed = TRUE)
  expect_error(get_quote("missing", doc), "Could not find")
})

test_that("lm_matrix matches lm() on standardized data", {
  d <- as.data.frame(scale(mtcars[, c("mpg", "wt", "hp")]))
  fit <- lm(mpg ~ wt + hp, data = d)
  out <- lm_matrix(cor(d), ind = c("wt", "hp"), dep = "mpg")
  expect_equal(as.vector(out$b), unname(coef(fit)[c("wt", "hp")]))
  expect_equal(out$R2, summary(fit)$r.squared)
})

test_that("get_quote numbers each kind of cross-reference", {
  refs <- c(fig = "Figure", tbl = "Table", eq = "Equation", thm = "Theorem",
            lem = "Lemma", cor = "Corollary", prp = "Proposition",
            cnj = "Conjecture", def = "Definition", exm = "Example",
            exr = "Exercise")
  for (i in seq_along(refs)) {
    doc <- withr::local_tempfile(fileext = ".qmd", lines = paste0(
      "[See @", names(refs)[i], "-a and @", names(refs)[i], "-b.]{#q}"))
    expect_equal(get_quote("q", doc, blockquote = FALSE),
                 paste0("See ", refs[[i]], " 1 and ", refs[[i]], " 2."))
  }
  doc <- withr::local_tempfile(fileext = ".qmd",
    lines = "[As in {apafg-scores} and {apatb-means}.]{#q}")
  expect_equal(get_quote("q", doc, blockquote = FALSE),
               "As in Figure 1 and Table 1.")
})

test_that("get_quote handles punctuation and overlapping labels", {
  doc <- withr::local_tempfile(fileext = ".qmd", lines = c(
    "[Scores rose (see @fig-gain); losses fell (@fig-gain-loss).]{#q}",
    "[Also @fig-gain: @fig-gain-loss? Yes, @tbl-means]{#r}"))
  expect_equal(get_quote("q", doc, blockquote = FALSE),
               "Scores rose (see Figure 1); losses fell (Figure 2).")
  expect_equal(get_quote("r", doc, blockquote = FALSE),
               "Also Figure 1: Figure 2? Yes, Table 1")
})

test_that("get_quote joins div lines without a trailing marker", {
  doc <- withr::local_tempfile(fileext = ".qmd", lines = c(
    ":::{#summary}", "First line.", "Second line.", ":::"))
  expect_equal(get_quote("summary", doc),
               "\n> First line.\n> Second line.")
  expect_equal(get_quote("summary", doc, blockquote = FALSE),
               "First line.\nSecond line.")
})

test_that("get_quote takes only the span's own brackets", {
  doc <- withr::local_tempfile(fileext = ".qmd", lines = c(
    "See [the site](https://x.org) and [this result]{#link}.",
    "[Effects were large [@smith2020; @lee2021].]{#cite}",
    "[Outer [inner [deep]] text]{#nested}",
    r"([A \[literal\] bracket]{#escaped})",
    "[]{#empty}",
    "[A span that",
    "continues]{#multiline}"))
  expect_equal(get_quote("link", doc, blockquote = FALSE), "this result")
  expect_equal(get_quote("cite", doc, blockquote = FALSE),
               "Effects were large [@smith2020; @lee2021].")
  expect_equal(get_quote("nested", doc, blockquote = FALSE),
               "Outer [inner [deep]] text")
  expect_equal(get_quote("escaped", doc, blockquote = FALSE),
               r"(A \[literal\] bracket)")
  expect_equal(get_quote("empty", doc, blockquote = FALSE), "")
  expect_equal(get_quote("multiline", doc, blockquote = FALSE),
               "A span that\ncontinues")
})
