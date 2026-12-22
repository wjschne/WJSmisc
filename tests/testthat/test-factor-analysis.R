test_that("make_indicators writes lavaan syntax", {
  out <- withr::with_seed(1, make_indicators("g", k = 2))
  expect_match(out, "^g =~ 0\\.\\d{3} \\* g_1 \\+ 0\\.\\d{3} \\* g_2$")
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
