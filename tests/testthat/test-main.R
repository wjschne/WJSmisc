library(testthat)


test_that("angle2vjust",{
  expect_equal(angle2vjust(0, degrees = TRUE), .5)
  expect_equal(angle2hjust(0, degrees = TRUE), -.25)
})


test_that("expect_subset", {
  expect_success(expect_subset(1:2, 1:3))
  expect_failure(expect_subset(1:12, 1:3))

})

skip_without_tex <- function() {
  skip_if_not(nzchar(Sys.which("latex")) && nzchar(Sys.which("dvisvgm")),
              "latex and dvisvgm are not both installed")
}

test_that("eqn2svg typesets a formula as one svg element of paths", {
  skip_without_tex()
  svg <- eqn2svg(r"(z = \frac{X - \mu}{\sigma})", preview = FALSE)
  expect_length(svg, 1)
  expect_match(svg, "^<svg fill='currentColor' ")
  expect_match(svg, "</svg>$")
  expect_match(svg, "<path ", fixed = TRUE)
  expect_match(svg, "width='[0-9.]+pt' height='[0-9.]+pt'")
  expect_no_match(svg, "<?xml", fixed = TRUE)
  # amssymb is loaded
  expect_match(eqn2svg(r"(\mathbb{R})", preview = FALSE), "^<svg")
  # Nothing is left in the temporary folder
  expect_length(list.files(tempdir(), "^eqn2svg"), 0)
})

test_that("eqn2svg explains LaTeX errors and bad input", {
  skip_without_tex()
  expect_error(eqn2svg(r"(\frac{x)", preview = FALSE),
               "LaTeX could not typeset `eqn`")
  expect_error(eqn2svg(c("x", "y"), preview = FALSE),
               "`eqn` must be a single string")
  expect_error(eqn2svg(NA_character_, preview = FALSE),
               "`eqn` must be a single string")
})

test_that("eqn2svg explains when latex or dvisvgm is missing", {
  local_mocked_bindings(program_path = function(program) "")
  expect_error(eqn2svg("x", preview = FALSE),
               "eqn2svg\\(\\) needs the latex program")
  local_mocked_bindings(program_path = function(program) {
    if (program == "dvisvgm") "" else "latex"
  })
  expect_error(eqn2svg("x", preview = FALSE),
               "eqn2svg\\(\\) needs the dvisvgm program")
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

test_that("skewed_axis() draws axis_title only when it is given", {
  labels_of <- function(...) {
    p <- ggplot() + skewed_axis(..., draw_axis_text = FALSE, color = "black")
    unlist(lapply(ggplot_build(p)$data, function(d) d$label))
  }
  expect_null(labels_of(0))
  expect_identical(labels_of(0, axis_title = "*X*"), "*X*")

  # Past the positive end of the axis, in the axis's direction
  p <- ggplot() + skewed_axis(pi / 2, axis_title = "Y", mu = 1, sigma = 2,
                              draw_axis_text = FALSE, color = "black")
  d <- ggplot_build(p)$data
  d <- d[[length(d)]]
  expect_equal(c(d$x, d$y), c(1, 1 + 4.4 * 2))
})

test_that("skewed_axis() is visible by default", {
  d <- ggplot_build(ggplot() + skewed_axis(0, axis_title = "X"))$data
  expect_length(d, 4)
  for (layer in d) expect_true(all(layer$colour == "black"))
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
  expect_error(cor_ellipse(mu = 1:3), "`mu` must have 1 or 2 values")
  expect_error(cor_ellipse(sigma = 1:3), "`sigma` must have 1 or 2 values")
  # A single sigma used to be copied into the means, which then failed
  d <- cor_ellipse(0, mu = c(10, 20), sigma = 2, n_points = 400)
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

test_that("p_value_apa rounds p-values in APA style", {
  expect_equal(p_value_apa(.01111), ".01")
  expect_equal(p_value_apa(.5), ".50")
  expect_equal(p_value_apa(.0001), "<.001")
  expect_equal(p_value_apa(.0004), "<.001")
  expect_equal(p_value_apa(.0001, max_digits = 4), ".0001")
  expect_equal(p_value_apa(.00001, max_digits = 4), "<.0001")
  expect_equal(p_value_apa(1), "1.00")
  expect_equal(p_value_apa(.01111, inline = TRUE), "$p=.01$")
  expect_equal(p_value_apa(.0001, inline = TRUE), "$p<.001$")
})

test_that("p_value_apa takes vectors and keeps NA", {
  expect_equal(p_value_apa(c(.01111, .5, .0004, NA, 1)),
               c(".01", ".50", "<.001", NA, "1.00"))
  expect_equal(p_value_apa(c(.5, .0004), inline = TRUE),
               c("$p=.50$", "$p<.001$"))
  expect_equal(p_value_apa(numeric()), character())
  expect_equal(p_value_apa(NA_real_), NA_character_)
  # Works in a data frame column
  d <- data.frame(p = c(.2, .049))
  d$p_text <- p_value_apa(d$p)
  expect_equal(d$p_text, c(".20", ".049"))
})

test_that("p_value_apa does not hide which side of .05 a value is on", {
  # Rounding to two decimals would give .05, so three are shown
  expect_equal(p_value_apa(c(.0451, .049, .05, .0504, .052, .0549)),
               c(".045", ".049", ".050", ".050", ".052", ".055"))
  # Farther away, two decimals as before
  expect_equal(p_value_apa(c(.0449, .045, .055, .056, .04, .06)),
               c(".04", ".04", ".06", ".06", ".04", ".06"))
  expect_equal(p_value_apa(.049, inline = TRUE), "$p=.049$")
  # Another alpha, or none
  expect_equal(p_value_apa(c(.0099, .0102, .049), alpha = .01),
               c(".010", ".010", ".05"))
  expect_equal(p_value_apa(.049, alpha = NULL), ".05")
  # With digits = 3, values that round to .050 get max_digits
  expect_equal(p_value_apa(c(.0497, .0512), digits = 3, max_digits = 4),
               c(".0497", ".051"))
  # The old name gets the same rule
  expect_equal(suppressWarnings(pvalueAPA(.049)), ".049")
})

test_that("p_value_apa checks its input", {
  expect_error(p_value_apa("0.05"), "`p` must be numeric")
  expect_error(p_value_apa(c(.5, 1.2)), "`p` must be between 0 and 1")
  expect_error(p_value_apa(-.1), "`p` must be between 0 and 1")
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

test_that("latex_array and insert_latex_color write LaTeX", {
  expect_equal(latex_array(diag(2)),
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
  skip_if_not_installed("readr")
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
  p <- plot_norm(90, 100, 15)
  expect_s3_class(p, "ggplot")
  expect_true(length(p$layers) > 0)
  m <- plot_moderation(moderator_values = c(Low = -1, High = 1),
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
  skip_if_not_installed("forcats")
  f1 <- psych::fa(psych::bfi[, 1:5], nfactors = 1)
  f2 <- psych::fa(psych::bfi[, 1:10], nfactors = 2)
  expect_false(inherits(plot_loading(f1), "patchwork"))
  expect_s3_class(plot_loading(f1), "ggplot")
  expect_s3_class(plot_loading(f2), "patchwork")
})

test_that("plot_loading puts each loading under its own factor", {
  skip_if_not_installed("GPArotation")
  skip_if_not_installed("forcats")
  f <- psych::fa(psych::bfi[, 1:25], nfactors = 3)
  # psych's order of MR1, MR2, and MR3 varies from run to run, so use names
  # that are never in alphabetical order
  factors <- c("MR2", "MR3", "MR1")
  colnames(f$loadings) <- factors
  dimnames(f$Phi) <- list(factors, factors)

  p <- plot_loading(f)
  shown <- p[[1]]$data
  expect_equal(as.character(shown$Factor_labels), shown$Factor)
  expect_equal(shown$Loadings,
               unclass(f$loadings)[cbind(as.character(shown$Test),
                                         as.character(shown$Factor_labels))])
  phi <- p[[2]]$data
  expect_equal(phi$r, unname(f$Phi[cbind(as.character(phi$Factor_col),
                                         as.character(phi$Factor_row))]))

  # New names go with the columns in psych's order
  named <- plot_loading(f, factor_names = c("one", "two", "three"))[[1]]$data
  expect_equal(as.character(named$Factor_labels),
               c("one", "two", "three")[match(named$Factor, factors)])
  expect_error(plot_loading(f, factor_names = "one"),
               "`factor_names` must have 3 names")
})

test_that("plot_loading shows only loadings for an orthogonal rotation", {
  skip_if_not_installed("forcats")
  f <- psych::fa(psych::bfi[, 1:10], nfactors = 2, rotate = "varimax")
  p <- plot_loading(f)
  expect_s3_class(p, "ggplot")
  expect_false(inherits(p, "patchwork"))
  expect_setequal(p$data$Factor, colnames(f$loadings))
})

test_that("cor_ellipse splits by y alone, and moving the means moves it", {
  # Splitting by y alone used to fail ("undefined columns selected")
  a <- cor_ellipse(.5, split_y = 0, n_points = 101)
  b <- cor_ellipse(.5, mu = c(0, 10), split_y = 10, n_points = 101)
  expect_setequal(unique(a$group), c("1", "2"))
  expect_equal(b$y, a$y + 10)
  expect_equal(b$x, a$x)
  c1 <- cor_ellipse(.5, split_x = 0, n_points = 101)
  c2 <- cor_ellipse(.5, mu = c(10, 0), split_x = 10, n_points = 101)
  expect_equal(c2$x, c1$x + 10)
})

# Old names ----

# Forget which old names have warned, so each test sees the first warning
reset_renamed <- function() {
  rm(list = ls(renamed_warned), envir = renamed_warned)
}

test_that("old function names still work and warn once per session", {
  reset_renamed()
  expect_warning(old <- pvalueAPA(.0001, maxdigits = 4),
                 "`pvalueAPA\\(\\)` was renamed `p_value_apa\\(\\)`")
  expect_equal(old, p_value_apa(.0001, max_digits = 4))
  expect_no_warning(pvalueAPA(.5))
  expect_equal(pvalueAPA(.01111, mindigits = 3), p_value_apa(.01111, digits = 3))

  expect_warning(old <- latexarray(diag(2), includenames = FALSE),
                 "`latexarray\\(\\)` was renamed `latex_array\\(\\)`")
  expect_equal(old, latex_array(diag(2), include_names = FALSE))

  expect_warning(old <- plotnorm(90, 100, 15), "renamed `plot_norm\\(\\)`")
  expect_s3_class(old, "ggplot")

  expect_warning(old <- modregplot(interaction_coef = 1),
                 "renamed `plot_moderation\\(\\)`")
  expect_s3_class(old, "ggplot")
})

test_that("old argument names still work and warn once per session", {
  reset_renamed()
  expect_warning(
    v <- angle2vjust(90, as_degrees = TRUE),
    "In angle2vjust\\(\\), `as_degrees` was renamed `degrees`")
  expect_equal(v, angle2vjust(90, degrees = TRUE))
  expect_no_warning(angle2vjust(90, as_degrees = TRUE))
  # Each function warns about its own old argument, positional calls work
  expect_warning(angle2hjust(90, as_degrees = TRUE), "angle2hjust")
  expect_equal(angle2hjust(90, 1.5, TRUE), angle2hjust(90, degrees = TRUE))

  w <- testthat::capture_warnings(
    d <- cor_ellipse(0, mean = 5, sd = 2, p = .5, n_points = 50))
  expect_length(grep("was renamed", w), 3)
  expect_equal(d, cor_ellipse(0, mu = 5, sigma = 2, ci = .5, n_points = 50))

  expect_warning(
    out <- multivariate_ci(x = c(a = 130, b = 70), rxx = c(.92, .9),
                           mu = c(100, 100),
                           sigma = matrix(c(225, 90, 90, 225), 2),
                           v_names = c("A", "B")),
    "`v_names` was renamed `variable_names`")
  expect_equal(out$score, c("A", "B"))

  expect_warning(skewed_axis(pi / 2, family = "serif"),
                 "`family` was renamed `font_family`")

  skip_if_not_installed("GPArotation")
  skip_if_not_installed("forcats")
  f1 <- psych::fa(psych::bfi[, 1:5], nfactors = 1)
  expect_warning(p <- plot_loading(f1, font_size = 20),
                 "`font_size` was renamed `text_size`")
  expect_equal(p$theme$text$size, 20)
})

# The heat map of a cor_heat() plot (the third panel when it has
# dendrograms), and the correlation matrix it draws, rebuilt from its cells
# with the variables in the order shown
heat_panel <- function(p) if (inherits(p, "patchwork")) p[[3]] else p
drawn_matrix <- function(p) {
  heat <- heat_panel(p)
  cells <- heat$data
  n <- max(cells$row)
  m <- matrix(NA_real_, n, n)
  m[cbind(cells$row, cells$col)] <- cells$r
  vars <- ggplot2::layer_scales(heat)$x$get_labels()
  dimnames(m) <- list(vars, vars)
  m
}

test_that("cor_heat accepts its old argument names", {
  reset_renamed()
  R <- tri2cor(c(.3, .4, .5), c("A", "B", "C"))
  w <- testthat::capture_warnings(
    out <- cor_heat(R, test_names = c("x", "y", "z"), heat.lim = c(-.5, .5),
                    heat.pal.values = c(0, .5, 1), dendrograms = FALSE,
                    reorder_vars = FALSE))
  expect_length(grep("was renamed", w), 3)
  expect_equal(colnames(drawn_matrix(out)), c("x", "y", "z"))
  expect_equal(out$scales$get_scales("fill")$limits, c(-.5, .5))
  # The new names give no warning
  expect_no_warning(
    cor_heat(R, variable_names = c("x", "y", "z"), heat_lim = c(-.5, .5),
             heat_pal_values = c(0, .5, 1), dendrograms = FALSE,
             reorder_vars = FALSE))
})

test_that("cor_heat correlates raw data and uses correlation matrices as given", {
  d <- mtcars[, c("mpg", "wt", "hp")]
  expected <- stats::cor(d)

  # A matrix of raw data that is not symmetric used to stop with
  # "object 'r' not found"
  expect_equal(drawn_matrix(cor_heat(as.matrix(d), reorder_vars = FALSE)),
               expected)
  expect_equal(drawn_matrix(cor_heat(d, reorder_vars = FALSE)), expected)

  # A correlation matrix is used as given, even with column names only
  R <- unname(expected)
  colnames(R) <- colnames(d)
  expect_equal(drawn_matrix(cor_heat(R, reorder_vars = FALSE)), expected)
})

test_that("cor_heat orders variables by cluster analysis, with dendrograms", {
  d <- psych::bfi[, 1:10]
  r <- stats::cor(d, use = "pairwise")
  hc <- stats::hclust(stats::dist(r))
  p <- cor_heat(d)
  expect_s3_class(p, "patchwork")
  # Same order as superheat's pretty.order, which cor_heat() used before
  expect_equal(colnames(drawn_matrix(p)), colnames(r)[hc$order])
  expect_equal(drawn_matrix(p), r[hc$order, hc$order])
  expect_equal(heat_panel(p)$data$label[1], "1")
  # Without dendrograms, a plain ggplot in the same order
  q <- cor_heat(d, dendrograms = FALSE)
  expect_false(inherits(q, "patchwork"))
  expect_equal(colnames(drawn_matrix(q)), colnames(r)[hc$order])
  # It draws, including with the vignettes' `margins`
  f <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  withr::defer(grDevices::dev.off())
  expect_no_error(print(cor_heat(d, margins = 0.1)))
})

test_that("cor_heat warns that superheat arguments are ignored", {
  R <- tri2cor(c(.3, .4, .5), c("A", "B", "C"))
  expect_warning(cor_heat(R, smooth.heat = TRUE, legend = TRUE),
                 "ignored: smooth.heat, legend")
})

test_that("dendrogram_segments draws each merge at its height", {
  hc <- stats::hclust(stats::dist(c(a = 0, b = 1, c = 5)))
  s <- dendrogram_segments(hc)
  # Three segments per merge: two uprights and a crossbar
  expect_equal(nrow(s), 6)
  # Leaves start at height 0 at x = 1, 2, 3
  expect_setequal(s$x[s$y == 0], 1:3)
  # The last crossbar is at the top
  expect_equal(max(s$yend), max(hc$height))
  expect_equal(s$y[6], max(hc$height))
})

# Suggested packages ----

test_that("functions explain when a suggested package is missing", {
  local_mocked_bindings(has_package = function(pkg) FALSE)
  expect_error(expect_subset(1:2, 1:3),
               "expect_subset\\(\\) needs the testthat package")
  expect_error(paste_matrix_from_clipboard(),
               "paste_matrix_from_clipboard\\(\\) needs the clipr package")
  expect_error(irt_plot_app(), "irt_plot_app\\(\\) needs the shiny package")
  expect_error(plot_loading(list()),
               "plot_loading\\(\\) needs the forcats package")
})

test_that("each package a function needs is checked", {
  # Only the named package is missing
  missing_only <- function(missing) {
    local_mocked_bindings(has_package = function(pkg) pkg != missing,
                          .env = parent.frame())
  }
  missing_only("readr")
  expect_error(paste_matrix_from_clipboard(), "needs the readr package")
  missing_only("rstudioapi")
  expect_error(paste_matrix_from_clipboard(), "needs the rstudioapi package")
})

test_that("eqn2svg's preview needs htmltools; the svg itself does not", {
  local_mocked_bindings(
    latex_to_svg = function(eqn) "<svg></svg>",
    has_package = function(pkg) FALSE)
  expect_error(eqn2svg("x", preview = TRUE),
               "eqn2svg\\(preview = TRUE\\) needs the htmltools package")
  expect_equal(eqn2svg("x", preview = FALSE), "<svg></svg>")
})

test_that("attach_function assigns only arguments with defaults", {
  f <- function(x, wjsmisc_test_a = 1, wjsmisc_test_b = "b") x
  withr::defer(rm(list = c("wjsmisc_test_a", "wjsmisc_test_b"),
                  envir = .GlobalEnv))
  attach_function(f)
  expect_equal(get("wjsmisc_test_a", envir = .GlobalEnv), 1)
  expect_equal(get("wjsmisc_test_b", envir = .GlobalEnv), "b")
})

test_that("expect_subset reports each missing element once, keeping its type", {
  expect_failure(expect_subset(c(1, 4, 4, 5), 1:3), "4, 5")
  expect_success(expect_subset(factor("a"), c("a", "b")))
})

# parallel_analysis() and psych::fa.parallel() run with the same seed.
# fa.parallel() can simulate on several cores, where the seed does not make
# the results repeatable, so it is held to one (TEST-3).
both_analyses <- function(d, ..., factor_based = TRUE) {
  withr::local_options(mc.cores = 1)
  withr::with_seed(1, utils::capture.output(
    pa <- psych::fa.parallel(d, fm = "pa", plot = FALSE, n.iter = 5, ...)))
  p <- withr::with_seed(
    1, parallel_analysis(d, factor_based = factor_based, n.iter = 5, ...))
  list(pa = pa, plot = p)
}

# The eigenvalues plotted for one line, in order
eigenvalues <- function(p, type) {
  d <- p$data[p$data$Type == type, ]
  d$Eigenvalues[order(d$Factors)]
}

test_that("parallel_analysis plots psych's factor eigenvalues", {
  x <- both_analyses(psych::bfi[1:400, 1:10])
  expect_s3_class(x$plot, "ggplot")
  expect_equal(eigenvalues(x$plot, "Observed Data"), x$pa$fa.values)
  expect_equal(eigenvalues(x$plot, "Simulated Data"), x$pa$fa.sim)

  # The last factor to keep is marked and named in the title
  n <- x$pa$nfact
  expect_gt(n, 1)
  expect_match(x$plot$labels$title, "based on factor analysis", fixed = TRUE)
  expect_match(x$plot$labels$title, paste("suggests", n, "factors."),
               fixed = TRUE)
  point <- ggplot2::layer_data(x$plot, 4)
  expect_equal(c(point$x, point$y), c(n, x$pa$fa.values[n]))
  expect_equal(ggplot2::layer_data(x$plot, 3)$label, "Last suggested factor")
  expect_equal(x$plot$scales$get_scales("x")$name, "Factors")
})

test_that("parallel_analysis plots component eigenvalues when not factor based", {
  x <- both_analyses(psych::bfi[1:400, 1:10], factor_based = FALSE)
  expect_equal(eigenvalues(x$plot, "Observed Data"), x$pa$pc.values)
  expect_equal(eigenvalues(x$plot, "Simulated Data"), x$pa$pc.sim)
  expect_match(x$plot$labels$title, "based on principal component analysis",
               fixed = TRUE)
  n <- x$pa$ncomp
  expect_equal(ggplot2::layer_data(x$plot, 4)$y, x$pa$pc.values[n])
  # Named as components, not factors
  expect_match(x$plot$labels$title, paste("suggests", n, "components."),
               fixed = TRUE)
  expect_equal(ggplot2::layer_data(x$plot, 3)$label,
               "Last suggested component")
  expect_equal(x$plot$scales$get_scales("x")$name, "Components")
})

test_that("parallel_analysis marks no point when no components are suggested", {
  # Uncorrelated variables
  noise <- withr::with_seed(
    2, as.data.frame(matrix(stats::rnorm(1200), ncol = 6)))
  x <- both_analyses(noise, factor_based = FALSE)
  expect_equal(x$pa$ncomp, 0)
  expect_match(x$plot$labels$title, "suggests 0 components.", fixed = TRUE)
  expect_equal(nrow(ggplot2::layer_data(x$plot, 4)), 0)
})

test_that("parallel_analysis uses its colors and font and passes on arguments", {
  d <- psych::bfi[1:400, 1:10]
  withr::local_options(mc.cores = 1)
  p <- withr::with_seed(
    1, parallel_analysis(d, vcolors = c("black", "orange"),
                         font_family = "serif", n.iter = 5))
  lines <- ggplot2::layer_data(p, 1)
  # Observed first, then simulated
  expect_equal(unique(lines$colour[order(lines$group)]), c("black", "orange"))
  expect_equal(p$theme$text$family, "serif")
  expect_equal(ggplot2::layer_data(p, 3)$family, "serif")

  # A correlation matrix needs n.obs, which reaches psych::fa.parallel()
  R <- stats::cor(d, use = "pairwise")
  x <- both_analyses(R, n.obs = 400)
  expect_equal(eigenvalues(x$plot, "Simulated Data"), x$pa$fa.sim)
})

test_that("formatters keep NA as NA", {
  x <- c(-0.5, NA, 0.25, NA)
  expect_equal(remove_leading_zero(x), c("-.50", NA, ".25", NA))
  expect_equal(signs_centered(c(-1, NA, 2, NA)), c("\u22121\u2007", NA, "2", NA))
  expect_equal(prob_label(x), c("\u2212.50", NA, ".25", NA))
  expect_equal(prob_label(x, digits = 2), c("\u2212.50", NA, ".25", NA))
  expect_equal(prob_label(x, digits = 2, max_digits = 3),
               c("\u2212.50", NA, ".25", NA))
  p <- c(0.001, NA, 0.5, NA, 0.999)
  expect_equal(proportion_round(p), c(0.001, NA, 0.5, NA, 0.999))
  expect_equal(proportion2percentile(p, add_percent_character = TRUE),
               c(".1%", NA, "50%", NA, "99.9%"))
  expect_equal(snake2subscript(c("x_1", NA, "y")), c("x<sub>1</sub>", NA, "y"))
  expect_equal(str_wrap_equal(c("a b", NA)), c("a b", NA))

  # A plain NA is logical, not numeric
  for (f in list(remove_leading_zero, signs_centered, prob_label,
                 \(x) prob_label(x, digits = 2), proportion2percentile,
                 snake2subscript, str_wrap_equal)) {
    expect_identical(f(NA), NA_character_)
  }
})

test_that("cor_text keeps missing correlations as NA", {
  R <- tri2cor(c(.5, NA, -.3), LETTERS[1:3])
  out <- cor_text(R)
  expect_equal(is.na(out), is.na(R))
  expect_equal(out["A", "B"], " .50")
  expect_equal(unname(diag(out)), rep("1", 3))
  R["A", "A"] <- NA
  expect_true(is.na(cor_text(R)["A", "A"]))
  expect_equal(unname(diag(cor_text(R, remove_diagonal = TRUE))), rep("", 3))
  expect_true(all(is.na(cor_text(matrix(NA, 2, 2)))))
})

test_that("prob_label with digits labels negative values like positive ones", {
  p <- c(.00123, .01, .123, .5, .988, .995, .99986, 1)
  expect_no_warning(negative <- prob_label(-p, digits = 2))
  expect_equal(negative, paste0("\u2212", prob_label(p, digits = 2)))
})

test_that("str_wrap_equal keeps empty text", {
  expect_equal(str_wrap_equal(c("", "a b")), c("", "a b"))
})

test_that("rotate2dmatrix keeps the names of x", {
  x <- matrix(1:4, 2, dimnames = list(c("a", "b"), c("x", "y")))
  expect_equal(rotate2dmatrix(x, pi), -x)
  origin <- matrix(0, 1, 2, dimnames = list("o", c("ox", "oy")))
  expect_equal(dimnames(rotate2dmatrix(x, pi, origin = origin)), dimnames(x))
  expect_null(dimnames(rotate2dmatrix(unname(x), pi)))
})

test_that("str_wrap_equal handles every line break and slash", {
  expect_equal(str_wrap_equal("a\nb\nc\r\nd"), "a b c d")
  expect_equal(str_wrap_equal("aa/bb/cc/dd"), "aa/bb/cc/dd")
  # Lines can break after any slash
  expect_equal(str_wrap_equal("aaaa/bbbb/cccc", max_width = 6),
               "aaaa/\nbbbb/\ncccc")
  # Spaces around a slash are kept, and double slashes are not split
  expect_equal(str_wrap_equal("and / or"), "and / or")
  expect_equal(str_wrap_equal("https://a", max_width = 4), "https://\na")
  # Many long words, each on its own line
  words <- rep("abcdefghij", 40)
  expect_equal(str_wrap_equal(paste(words, collapse = " "), max_width = 100,
                              sep = " "), paste(words, collapse = " "))
  expect_equal(str_wrap_equal(paste(rep("abcdefghij", 40), collapse = "/"),
                              max_width = 3, sep = ""),
               paste(rep("abcdefghij", 40), collapse = "/"))
})

test_that("proportion2percentile does not use scientific notation", {
  expect_equal(proportion2percentile(c(1e-7, 2.5e-9, .5), digits = 3),
               c(".00001", ".00000025", "50"))
  expect_equal(proportion2percentile(1e-7, remove_leading_zero = FALSE,
                                     add_percent_character = TRUE),
               "0.00001%")
})

test_that("cor_text(r) and insert_latex_color(m) still work", {
  reset_renamed()
  expect_warning(old <- cor_text(r = R3, digits = 3),
                 "In cor_text\\(\\), `r` was renamed `R`")
  expect_equal(old, cor_text(R3, 3))
  expect_no_warning(cor_text(r = R3))

  M <- matrix(1:4, 2)
  colors <- matrix(c("red", NA, NA, NA), 2)
  expect_warning(old <- insert_latex_color(m = M, color_cells = colors),
                 "`m` was renamed `M`")
  expect_equal(old, insert_latex_color(M, colors))
})

test_that("an old argument name with a value in the new one is an error", {
  # The 3 was meant for digits, but is matched to R
  expect_error(cor_text(r = R3, 3), "`r` was renamed `R`, and both have")
  expect_error(insert_latex_color(m = diag(2), diag(2) * NA),
               "`m` was renamed `M`, and both have")
  expect_error(angle2vjust(1, degrees = TRUE, as_degrees = TRUE),
               "`as_degrees` was renamed `degrees`, and both have")
})

# Input checks ----

test_that("matrix functions explain input they cannot use", {
  expect_error(cor2pcor(1:3), "`R` must be a matrix of numbers")
  expect_error(cor2pcor(as.data.frame(R3)), "as.matrix\\(\\)")
  expect_error(cor2pcor(R3[1:2, ]), "must be a square matrix, not 2 x 3")
  expect_error(cor2pcor(matrix(1, 2, 2)), "`R` cannot be inverted")
  expect_error(cor2pcor(matrix(c(1, NA, NA, 1), 2)), "missing values")
  expect_error(cor_text(R3[1:2, ]), "must be a square matrix")
  expect_error({x <- R3; cornames(x) <- c("a", "b")}, "there are 2 names")
  x <- R3
  cornames(x) <- NULL
  expect_null(colnames(x))
  expect_null(rownames(x))
  expect_error(tri2cor(c(50, 40, 30)), "`x` must be between -1 and 1, not 50")
  expect_no_error(tri2cor(c(1 + 1e-12, NA, 0)))
  expect_error(latex_array(1:3), "`M` must be a matrix or data frame")
  expect_error(latex_array(diag(2), left = NA), "one delimiter")
  expect_equal(latex_array(diag(2), left = NULL, right = NULL),
               latex_array(diag(2)))
  expect_error(insert_latex_color(diag(2), c("red", NA, NA)),
               "`color_cells` must have 4 colors")
  expect_error(insert_latex_color(R3, R3 * NA, color_rownames = c("red", NA)),
               "`color_rownames` must have 3 colors")
  expect_true(all(grepl("red", insert_latex_color(diag(2), "red"))))
})

test_that("lm_matrix reads names and column numbers alike", {
  R <- tri2cor(c(.5, .4, .3, .2, .1, .6), LETTERS[1:4])
  expect_equal(lm_matrix(R, c(1, 3), 4), lm_matrix(R, c("A", "C"), "D"))
  expect_equal(lm_matrix(R, 4:2, 1), lm_matrix(R, c("D", "C", "B"), "A"))
  # Against lm(), with data that have exactly these correlations
  z <- withr::with_seed(1, scale(matrix(rnorm(200), 50)))
  z <- z %*% solve(chol(stats::cor(z))) %*% chol(R)
  d <- stats::setNames(as.data.frame(z), LETTERS[1:4])
  fit <- stats::lm(D ~ A + C, d)
  out <- lm_matrix(R, c(1, 3), 4)
  expect_equal(as.numeric(out$b), unname(stats::coef(fit)[-1]))
  expect_equal(as.numeric(out$R2), summary(fit)$r.squared)

  expect_error(lm_matrix(R, c("A", "Z"), "D"), "`ind` .* Not found: Z")
  expect_error(lm_matrix(R, 1:2, 5), "`dep` .* Not found: 5")
  expect_error(lm_matrix(R, c("A", "D"), "D"), "variables in common")
})

test_that("cor_heat explains data it cannot use", {
  expect_error(cor_heat(1:5), "`d` must be a data frame or a matrix")
  expect_error(cor_heat(datasets::iris), "Not numeric: Species")
  expect_error(cor_heat(R3, c("a", "b")), "must have 3 names")
  constant <- data.frame(a = 1:5, b = 1, c = c(2, 1, 4, 3, 5))
  expect_error(suppressWarnings(cor_heat(constant)), "reorder_vars = FALSE")
  expect_s3_class(suppressWarnings(cor_heat(constant, reorder_vars = FALSE)),
                  "ggplot")
})

test_that("statistical functions explain values that are out of range", {
  expect_error(cor_ellipse(c(.1, .2)), "`r` must have 1 value, not 2")
  expect_error(cor_ellipse(NA), "`r` must not have missing values")
  expect_error(cor_ellipse(.5, ci = 95), "`ci` must be between 0 and 1")
  expect_error(cor_ellipse(.5, sigma = -1), "`sigma` must be 0 or more")
  x <- c(a = 90, b = 95)
  V <- diag(2) * 225
  expect_error(multivariate_ci(x, 90, 100, V), "`rxx` must be between 0 and 1")
  expect_error(multivariate_ci(x, .9, 100, V, ci = 95), "`ci` must be between")
  expect_error(multivariate_ci(x, .9, 1:3, V), "`mu` must have 1 or 2 values")
  expect_error(multivariate_ci(x, .9, 100, 15), "`sigma` must be a matrix")
  expect_error(multivariate_ci(x, .9, 100, diag(3)), "2 x 2 covariance matrix")
  expect_error(multivariate_ci(unname(x), .9, 100, V), "`variable_names`")
  expect_error(pthreshold(80, 70, 90, 100, 15), "`rxx` must be between 0 and 1")
  expect_error(pthreshold(80, 70, .9, 100, -15), "`sigma` must be greater than 0")
  expect_equal(is.na(pthreshold(c(80, NA), 70, .9, 100, 15)), c(FALSE, TRUE))
  expect_error(x2z(1:3, sigma = -1), "`sigma` must be 0 or more")
  expect_error(x2z("a"), "`x` must be numeric, not character")
  expect_error(rbeta_ms(1, .5, -.1), "`sigma` must be 0 or more")
  expect_error(rbeta_ms(1, NA), "`mu` must not have missing values")
  expect_error(make_indicators("g", mu = c(.5, .6)), "must have 1 or 3 values")
  expect_error(make_indicators("g", k = 0), "`k` must be one whole number")
  expect_error(make_indicators(c("g", "h")), "`latent` must be one name")
})

test_that("plots and text functions explain input they cannot use", {
  skip_if_not_installed("forcats")
  expect_error(plot_norm(sigma = -1), "`sigma` must be greater than 0")
  expect_error(plot_norm(c(-1, 1)), "`x` must have 1 value")
  expect_error(skewed_axis(0, sigma = 0), "`sigma` must be greater than 0")
  expect_error(plot_loading(list(a = 1)), "output of psych::fa\\(\\)")
  expect_error(str_wrap_equal("a b", 0), "`max_width` must be 1 or more")
  expect_no_warning(expect_error(get_quote("a", "nofile.md"),
                                 "`file` was not found: nofile.md"))
  expect_error(get_quote(c("a", "b"), "nofile.md"), "`id` must be one id")
})

test_that("cor_heat takes text_size in points", {
  sizes <- function(p) {
    c(labels = ggplot2::layer_data(p, 2)$size[1] * ggplot2::.pt,
      names = ggplot2::calc_element("axis.text.x", p$theme)$size)
  }
  p <- cor_heat(R3, dendrograms = FALSE, text_size = 9)
  expect_equal(sizes(p), c(labels = 9, names = 9))
  # The default is the size it was when it was 4 mm
  expect_equal(sizes(cor_heat(R3, dendrograms = FALSE)),
               c(labels = 4, names = 4) * ggplot2::.pt, tolerance = .01)

  reset_renamed()
  expect_warning(cor_heat(R3, text_size = 4), "use `text_size = 11.4`")
  expect_no_warning(cor_heat(R3, text_size = 4))
  expect_error(cor_heat(R3, text_size = 0), "`text_size` must be greater than 0")
})

test_that("counter leaves the global environment alone", {
  before <- ls(globalenv(), all.names = TRUE)
  withr::defer(rm("test-global", envir = counters))
  expect_equal(counter("test-global"), 1)
  expect_equal(counter("test-global"), 2)
  # Counters are independent, and a name can be a number
  expect_equal(counter(12345, reset = TRUE, start = 10), 10)
  expect_equal(counter("12345"), 11)
  expect_equal(counter("test-global"), 3)
  expect_equal(ls(globalenv(), all.names = TRUE), before)
  expect_error(counter(c("a", "b")), "`x` must be the name of one counter")
})
