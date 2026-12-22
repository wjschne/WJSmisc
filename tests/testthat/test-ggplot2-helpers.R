test_that("angle2vjust",{
  expect_equal(angle2vjust(0, degrees = TRUE), .5)
  expect_equal(angle2hjust(0, degrees = TRUE), -.25)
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

test_that("geom_richlabel makes a rich-text layer", {
  g <- ggplot2::ggplot(data.frame(x = 1, y = 1, l = "a"),
                       ggplot2::aes(x, y)) +
    geom_richlabel(ggplot2::aes(label = l))
  expect_s3_class(g$layers[[1]]$geom, "GeomRichText")
})

test_that("ggtext_size converts points to ggplot2 size", {
  expect_equal(ggtext_size(16), 16 * .8 / ggplot2::.pt, tolerance = 1e-6)
})
