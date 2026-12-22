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
