test_that("prob_label", {
  expect_equal(prob_label(c(.0010, .00123, .010, .09, .091, .4, .6, 0.988, .99, .998, .999, .99986), digits = 2),
               c(".001", ".0012", ".01", ".090", ".091", ".40", ".60", ".99", ".99", ".998", ".999", ".9999"))
})

test_that("remove leading zero", {
  expect_equal(remove_leading_zero(0.5, digits = 2), ".50")
  expect_equal(remove_leading_zero(-0.5, digits = 2), "-.50")
  expect_equal(remove_leading_zero(1.5, digits = 2), "1.50")
  expect_equal(remove_leading_zero(0, digits = 2), ".00")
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

test_that("prob_label with digits labels negative values like positive ones", {
  p <- c(.00123, .01, .123, .5, .988, .995, .99986, 1)
  expect_no_warning(negative <- prob_label(-p, digits = 2))
  expect_equal(negative, paste0("\u2212", prob_label(p, digits = 2)))
})

test_that("proportion2percentile does not use scientific notation", {
  expect_equal(proportion2percentile(c(1e-7, 2.5e-9, .5), digits = 3),
               c(".00001", ".00000025", "50"))
  expect_equal(proportion2percentile(1e-7, remove_leading_zero = FALSE,
                                     add_percent_character = TRUE),
               "0.00001%")
})
