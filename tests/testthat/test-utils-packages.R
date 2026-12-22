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
