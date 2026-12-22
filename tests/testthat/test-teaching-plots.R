test_that("plot functions return ggplot objects with their layers", {
  p <- plot_norm(90, 100, 15)
  expect_s3_class(p, "ggplot")
  expect_true(length(p$layers) > 0)
  m <- plot_moderation(moderator_values = c(Low = -1, High = 1),
                  interaction_coef = 1)
  expect_s3_class(m, "ggplot")
  expect_equal(m$labels$x, "X")
})
