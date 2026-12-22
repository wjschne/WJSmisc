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
