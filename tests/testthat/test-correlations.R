test_that("tri2cor",{
  expect_error(tri2cor(c(.2,.5)), regexp = "`x` has 2 values")
  expect_error(tri2cor(.5, variable_names = "A"), regexp = "`variable_names` must have 2 names for this matrix, not 1.")
  expect_equal(tri2cor(.5, variable_names = c("A","B")), matrix(c(1,.5,.5,1), 2, dimnames = list(c("A","B"),c("A","B"))))
})

test_that("lm_matrix matches lm() on standardized data", {
  d <- as.data.frame(scale(mtcars[, c("mpg", "wt", "hp")]))
  fit <- lm(mpg ~ wt + hp, data = d)
  out <- lm_matrix(cor(d), ind = c("wt", "hp"), dep = "mpg")
  expect_equal(as.vector(out$b), unname(coef(fit)[c("wt", "hp")]))
  expect_equal(out$R2, summary(fit)$r.squared)
})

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
