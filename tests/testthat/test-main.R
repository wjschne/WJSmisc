library(testthat)


test_that("angle2vjust",{
  expect_equal(angle2vjust(0, as_degrees = TRUE), .5)
  expect_equal(angle2hjust(0, as_degrees = TRUE), -.25)
})


test_that("expect_subset", {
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
               regexp = "`x` must be numeric")
  expect_error(rotate2dmatrix(c(0,1), theta = pi, origin = c("x", "y")),
               regexp = "`origin` must be numeric")

  # x is vector but not of length 2
  expect_error(rotate2dmatrix(c(0,1,2), theta = pi),
               regexp = "`x` must be a 2-column matrix or a length-2 vector, not a length-3 vector")
  # x is a matrix but not with 2 columns
  expect_error(rotate2dmatrix(matrix(c(0,1)), theta = pi),
               regexp = "`x` must be a 2-column matrix or a length-2 vector, not a 1-column matrix")


  # origin is a vector but not of length 2
  expect_error(rotate2dmatrix(c(0,1),
                              theta = pi,
                              origin = c(0,1,2)),
               regexp = "`origin` must be a 2-column matrix or a length-2 vector")
  # origin is a matrix but not with 2 columns
  expect_error(
    rotate2dmatrix(matrix(c(0,1), ncol = 2),
                   theta = pi,
                   origin = matrix(2, nrow = 2, ncol = 1)),
    regexp = "`origin` must be a 2-column matrix or a length-2 vector")
  # origin has neither 1 row nor one row per point
  expect_error(
    rotate2dmatrix(matrix(1:6, ncol = 2), theta = pi,
                   origin = matrix(0, nrow = 2, ncol = 2)),
    regexp = "as many rows as `x` \\(3\\), not 2")
})

test_that("rotate2dmatrix rotates each point about its own origin row", {
  x <- matrix(c(1, 2, 0, 0), ncol = 2)
  origin <- matrix(c(0, 2, 0, 0), ncol = 2)
  # Used to be rearranged by row, mixing up the two origins
  expect_equal(rotate2dmatrix(x, pi, origin = origin),
               matrix(c(-1, 2, 0, 0), ncol = 2), tolerance = 1e-12)
  # A 1-row origin applies to every point
  expect_equal(rotate2dmatrix(x, pi, origin = matrix(c(1, 0), nrow = 1)),
               matrix(c(1, 0, 0, 0), ncol = 2), tolerance = 1e-12)
})


test_that("str_wrap_equal",{
  expect_equal(str_wrap_equal("Split this sentence in half.", max_width = 20), "Split this\nsentence in half.")
})









test_that("signs_centered", expect_equal(signs_centered(-1), "−1 "))

test_that("signs_centered labels draw on a Cairo device", {
  skip_if_not(capabilities("cairo"))
  p <- ggplot2::ggplot(data.frame(x = -4:0, y = -4:0), ggplot2::aes(x, y)) +
    ggplot2::scale_x_continuous(labels = signs_centered)
  built <- ggplot2::ggplot_build(p)
  expect_equal(built$layout$panel_params[[1]]$x$get_labels(),
               c("−4 ", "−3 ", "−2 ",
                 "−1 ", "0"))
  f <- withr::local_tempfile(fileext = ".pdf")
  grDevices::cairo_pdf(f)
  withr::defer(grDevices::dev.off())
  expect_no_warning(print(p))
})

test_that("skewed_axis",{
  expect_no_warning(ggplot(data.frame(x = c(0,1), y = c(4,4))) + skewed_axis(pi / 2))
})


test_that("vector_angle checks its input", {
  expect_error(vector_angle(x = 1), regexp = "`x` must be a length-2 vector, not length 1")
  expect_error(vector_angle(x = c(1,2), origin = c(0,1,2)), regexp = "`origin` must be a length-2 vector, not length 3")
  expect_equal(vector_angle(x = c(-1,-1), degrees = TRUE), 225)
})

test_that("tri2cor",{
  expect_error(tri2cor(c(.2,.5)), regexp = "`x` has 2 values")
  expect_error(tri2cor(.5, variable_names = "A"), regexp = "`variable_names` must have 2 names for this matrix, not 1.")
  expect_equal(tri2cor(.5, variable_names = c("A","B")), matrix(c(1,.5,.5,1), 2, dimnames = list(c("A","B"),c("A","B"))))
})

test_that("vector_angle",{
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

# Correlation matrices ----

R3 <- tri2cor(c(.5, .4, .3), c("y", "x1", "x2"))

test_that("cor2pcor gives partial correlations with a unit diagonal", {
  pr <- cor2pcor(R3)
  expected <- -stats::cov2cor(solve(R3))
  diag(expected) <- 1
  expect_equal(pr, expected)
  expect_equal(dimnames(pr), dimnames(R3))
})

test_that("cornames<- sets row and column names together", {
  m <- diag(2)
  cornames(m) <- c("a", "b")
  expect_equal(dimnames(m), list(c("a", "b"), c("a", "b")))
})

test_that("cor_text formats correlations", {
  expect_equal(unname(cor_text(R3)[1, ]), c("1", ".50", ".40"))
  out <- cor_text(R3, remove_diagonal = TRUE, remove_leading_zero = FALSE)
  expect_equal(unname(diag(out)), c("", "", ""))
  expect_equal(unname(out[2, 1]), "0.50")
})

test_that("df2matrix uses the first column as row names", {
  m <- df2matrix(data.frame(r = c("a", "b"), x = 1:2, y = 3:4))
  expect_equal(m, matrix(1:4, 2, dimnames = list(c("a", "b"), c("x", "y"))))
  expect_equal(colnames(df2matrix(data.frame(x = 1:2),
                                  first_col_is_row_names = FALSE)), "x")
})

test_that("tri2cor explains impossible sizes and name counts", {
  expect_error(tri2cor(c(.1, .2)), "lower triangle")
  expect_error(tri2cor(c(.1, .2, .3), c("a", "b")),
               "`variable_names` must have 3 names")
})

test_that("cor_ellipse checks its input and recycles a single sd", {
  expect_error(cor_ellipse(1.5), "`r` must be a correlation")
  expect_error(cor_ellipse(mean = 1:3), "`mean` must have 1 or 2 values")
  expect_error(cor_ellipse(sd = 1:3), "`sd` must have 1 or 2 values")
  # A single sd used to be copied into `mean`, which then failed
  d <- cor_ellipse(0, mean = c(10, 20), sd = 2, n_points = 400)
  expect_equal(names(d), c("y", "x"))
  expect_equal(mean(range(d$x)), 10, tolerance = .01)
  expect_equal(mean(range(d$y)), 20, tolerance = .01)
  expect_equal(diff(range(d$x)), diff(range(d$y)), tolerance = .01)
  split <- cor_ellipse(.5, split_x = 0, split_y = 0, n_points = 100)
  expect_setequal(unique(split$group), c("1", "2", "3", "4"))
})

test_that("multivariate_ci gives the univariate estimates", {
  out <- multivariate_ci(x = c(a = 130, b = 70), rxx = c(a = .92, b = .9),
                         mu = c(100, 100),
                         sigma = matrix(c(225, 90, 90, 225), 2))
  expect_equal(out$mu_univariate, c(127.6, 73))
  expect_equal(out$see_univariate, 15 * sqrt(c(.92, .9) * (1 - c(.92, .9))))
})

# Formatting numbers ----

test_that("pvalueAPA rounds p-values in APA style", {
  expect_equal(pvalueAPA(.01111), ".01")
  expect_equal(pvalueAPA(.5), ".50")
  expect_equal(pvalueAPA(.0001), "<.001")
  expect_equal(pvalueAPA(.0004), "<.001")
  expect_equal(pvalueAPA(.0001, maxdigits = 4), ".0001")
  expect_equal(pvalueAPA(.00001, maxdigits = 4), "<.0001")
  expect_equal(pvalueAPA(1), "1.00")
  expect_equal(pvalueAPA(.01111, inline = TRUE), "$p=.01$")
  expect_equal(pvalueAPA(.0001, inline = TRUE), "$p<.001$")
})

test_that("proportions round toward the nearer bound", {
  expect_equal(proportion_round(c(.01111, .5)), c(.01, .5))
  expect_equal(proportion2percentile(c(.011111, .5, .999)),
               c("1", "50", "99.9"))
  expect_equal(proportion2percentile(.5, add_percent_character = TRUE), "50%")
})

test_that("pthreshold gives the probability of exceeding a threshold", {
  expect_equal(pthreshold(x = .5, threshold = 1, rxx = .9), 0.9666235,
               tolerance = 1e-6)
})

# Strings and LaTeX ----

test_that("snake2subscript subscripts only names with the separator", {
  expect_equal(snake2subscript(c("x_1", "y", "beta_12")),
               c("x<sub>1</sub>", "y", "beta<sub>12</sub>"))
  # Only the first separator starts the subscript
  expect_equal(snake2subscript("x_1_2"), "x<sub>1_2</sub>")
  # sep is plain text, not a regular expression
  expect_equal(snake2subscript("x.1", sep = "."), "x<sub>1</sub>")
  expect_equal(snake2subscript(c("a_1", "b_2"), collapse = ", "),
               "a<sub>1</sub>, b<sub>2</sub>")
})

test_that("cross_vectors pastes every combination", {
  expect_equal(cross_vectors(c("a", "b"), c("x", "y")),
               c("a_x", "a_y", "b_x", "b_y"))
  expect_equal(cross_vectors(c("a", "b"), 1:2, sep = "."),
               c("a.1", "a.2", "b.1", "b.2"))
})

test_that("counter counts by name and can be reset", {
  expect_equal(counter("test-counter", reset = TRUE), 1)
  expect_equal(counter("test-counter"), 2)
  expect_equal(counter("test-counter", reset = TRUE), 1)
  expect_equal(counter("test-counter-5", reset = TRUE, start = 5L), 5)
})

test_that("latexarray and insert_latex_color write LaTeX", {
  expect_equal(latexarray(diag(2)),
               "\\begin{array}{cc}\n1 & 0\\\\\n0 & 1\n\\end{array}")
  out <- insert_latex_color(matrix(1:4, 2),
                            matrix(c("red", NA, NA, "blue"), 2))
  expect_equal(out[1, 1], "\\color{red}{1}")
  expect_equal(out[2, 1], "2")
})

test_that("make_indicators writes lavaan syntax", {
  out <- withr::with_seed(1, make_indicators("g", k = 2))
  expect_match(out, "^g =~ 0\\.\\d{3} \\* g_1 \\+ 0\\.\\d{3} \\* g_2$")
})

test_that("ggtext_size converts points to ggplot2 size", {
  expect_equal(ggtext_size(16), 16 * .8 / ggplot2::.pt, tolerance = 1e-6)
})

test_that("attach_function assigns default arguments", {
  f <- function(x, wjsmisc_test_y = 2) x
  withr::defer(rm("wjsmisc_test_y", envir = .GlobalEnv))
  attach_function(f)
  expect_equal(get("wjsmisc_test_y", envir = .GlobalEnv), 2)
  expect_false(exists("x", envir = .GlobalEnv, inherits = FALSE) &&
                 identical(get("x", envir = .GlobalEnv), quote(expr = )))
})

# Clipboard, files, and plots ----

test_that("matrix_code writes code that rebuilds the table", {
  lines <- c("index\tvci\tvsi", "vci\t1\t0.5912", "vsi\t0.5912\t1")
  m <- eval(parse(text = matrix_code(lines, digits = 2)))
  expect_equal(m, matrix(c(1, .59, .59, 1), 2,
                         dimnames = list(c("vci", "vsi"), c("vci", "vsi"))))
  d <- eval(parse(text = matrix_code(lines, as_matrix = FALSE)))
  expect_s3_class(d, "data.frame")
  expect_equal(d$index, c("vci", "vsi"))
})

test_that("pdf2svg explains when the program is missing", {
  skip_if(nzchar(Sys.which("pdf2svg")), "pdf2svg is installed")
  expect_error(pdf2svg("figure"), "pdf2svg program was not found")
})

test_that("plot functions return ggplot objects with their layers", {
  p <- plotnorm(90, 100, 15)
  expect_s3_class(p, "ggplot")
  expect_true(length(p$layers) > 0)
  m <- modregplot(moderator_values = c(Low = -1, High = 1),
                  interaction_coef = 1)
  expect_s3_class(m, "ggplot")
  expect_equal(m$labels$x, "X")
  g <- ggplot2::ggplot(data.frame(x = 1, y = 1, l = "a"),
                       ggplot2::aes(x, y)) +
    geom_richlabel(ggplot2::aes(label = l))
  expect_s3_class(g$layers[[1]]$geom, "GeomRichText")
})

test_that("plot_loading returns a ggplot for one factor and a patchwork for more", {
  skip_if_not_installed("GPArotation")
  f1 <- psych::fa(psych::bfi[, 1:5], nfactors = 1)
  f2 <- psych::fa(psych::bfi[, 1:10], nfactors = 2)
  expect_false(inherits(plot_loading(f1), "patchwork"))
  expect_s3_class(plot_loading(f1), "ggplot")
  expect_s3_class(plot_loading(f2), "patchwork")
})
