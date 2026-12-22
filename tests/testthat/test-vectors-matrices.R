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

test_that("vector_angle checks its input", {
  expect_error(vector_angle(x = 1), regexp = "`x` must be a length-2 vector, not length 1")
  expect_error(vector_angle(x = c(1,2), origin = c(0,1,2)), regexp = "`origin` must be a length-2 vector, not length 3")
  expect_equal(vector_angle(x = c(-1,-1), degrees = TRUE), 225)
})

test_that("vector_angle",{
  expect_equal(vector_angle(x = c(-1,-1), degrees = TRUE), 225)
})

test_that("df2matrix uses the first column as row names", {
  m <- df2matrix(data.frame(r = c("a", "b"), x = 1:2, y = 3:4))
  expect_equal(m, matrix(1:4, 2, dimnames = list(c("a", "b"), c("x", "y"))))
  expect_equal(colnames(df2matrix(data.frame(x = 1:2),
                                  first_col_is_row_names = FALSE)), "x")
})

test_that("cross_vectors pastes every combination", {
  expect_equal(cross_vectors(c("a", "b"), c("x", "y")),
               c("a_x", "a_y", "b_x", "b_y"))
  expect_equal(cross_vectors(c("a", "b"), 1:2, sep = "."),
               c("a.1", "a.2", "b.1", "b.2"))
})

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

test_that("rotate2dmatrix keeps the names of x", {
  x <- matrix(1:4, 2, dimnames = list(c("a", "b"), c("x", "y")))
  expect_equal(rotate2dmatrix(x, pi), -x)
  origin <- matrix(0, 1, 2, dimnames = list("o", c("ox", "oy")))
  expect_equal(dimnames(rotate2dmatrix(x, pi, origin = origin)), dimnames(x))
  expect_null(dimnames(rotate2dmatrix(unname(x), pi)))
})
