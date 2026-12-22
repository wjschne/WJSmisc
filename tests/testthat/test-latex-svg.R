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

test_that("latex_array and insert_latex_color write LaTeX", {
  expect_equal(latex_array(diag(2)),
               "\\begin{array}{cc}\n1 & 0\\\\\n0 & 1\n\\end{array}")
  out <- insert_latex_color(matrix(1:4, 2),
                            matrix(c("red", NA, NA, "blue"), 2))
  expect_equal(out[1, 1], "\\color{red}{1}")
  expect_equal(out[2, 1], "2")
})

test_that("pdf2svg explains when the program is missing", {
  skip_if(nzchar(Sys.which("pdf2svg")), "pdf2svg is installed")
  expect_error(pdf2svg("figure"), "pdf2svg program was not found")
})
