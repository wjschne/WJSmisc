#' Create unique combinations of vectors
#'
#' @param ... vectors
#' @param sep Text to put between the values
#'
#' @return A character vector
#' @export
#'
#' @examples
#' cross_vectors(c("a", "b"), c(1,2))
cross_vectors <- function(..., sep = "_") {
  tidyr::expand_grid(...) %>%
    apply(1,
          paste0,
          collapse = sep)
}

#' Convert data.frame and tibbles to matrices with named rows and columns
#'
#' @param d data.frame or tibble
#' @param first_col_is_row_names Does the first column have the row names? If
#'   `FALSE`, all columns are kept as data.
#'
#' @return matrix
#' @export
#'
#' @examples
#'
#' d <- data.frame(rname = c("x1", "x2"), x1 = c(1,2), x2 = c(3,4))
#' df2matrix(d)
df2matrix <- function(d, first_col_is_row_names = TRUE) {
  d <- as.data.frame(d)
  if (first_col_is_row_names) {
    rownames(d) <- dplyr::pull(d, 1)
    d <- d[,-1, drop = FALSE]
  }
  as.matrix(d, rownames.force = TRUE)
}

#' Paste matrix code from clipboard
#'
#' @param digits Number of decimals to round to
#' @param as_matrix Convert to a matrix? If `FALSE`, the code makes a tibble.
#' @return The inserted code, invisibly. Called for its side effect of
#'   inserting the code at the cursor in RStudio.
#' @export
#' @examples
#' \dontrun{
#' # Needs RStudio, the clipr, readr, and rstudioapi packages, and a table
#' # copied to the clipboard (e.g., cells from Excel, with row names in the
#' # first column). Inserts code that rebuilds the table at the cursor. Also
#' # available as an RStudio addin.
#' paste_matrix_from_clipboard(digits = 2)
#' }
paste_matrix_from_clipboard <- function(digits = 2, as_matrix = TRUE) {
  fn <- "paste_matrix_from_clipboard()"
  check_package("clipr", fn)
  check_package("readr", fn)
  check_package("rstudioapi", fn)
  code <- matrix_code(clipr::read_clip(), digits = digits,
                      as_matrix = as_matrix)
  rstudioapi::insertText(code)
  invisible(code)
}

#' Rotate a 2-column matrix
#'
#' @param x A 2-column matrix, or a length-2 vector for one point
#' @param theta Angle in radians, or in degrees if `degrees = TRUE`
#' @param degrees Is `theta` in degrees instead of radians?
#' @param origin Point to rotate around: a length-2 vector, or a 2-column
#'   matrix with a row for each row of `x`
#'
#'
#' @return a rotated 2-column matrix, with the row and column names of `x`
#' @export
#'
#' @examples
#' x <- matrix(seq(10), ncol = 2)
#' rotate2dmatrix(x, pi)
rotate2dmatrix <- function(x, theta, degrees = FALSE, origin = c(0,0)) {

  if (!is.numeric(x)) stop("`x` must be numeric.", call. = FALSE)
  if (!is.numeric(origin)) stop("`origin` must be numeric.", call. = FALSE)

  if (is.matrix(x)) {
    if (ncol(x) != 2) {
      stop("`x` must be a 2-column matrix or a length-2 vector, not a ",
           ncol(x), "-column matrix.", call. = FALSE)
    }
  } else {
    if (length(x) != 2) {
      stop("`x` must be a 2-column matrix or a length-2 vector, not a ",
           "length-", length(x), " vector.", call. = FALSE)
    }
    x <- matrix(x, ncol = 2, nrow = 1)
  }

  if (is.matrix(origin)) {
    if (ncol(origin) != 2) {
      stop("`origin` must be a 2-column matrix or a length-2 vector, not a ",
           ncol(origin), "-column matrix.", call. = FALSE)
    }
    if (nrow(origin) == 1) {
      origin <- matrix(origin, nrow = nrow(x), ncol = 2, byrow = TRUE)
    }
    if (nrow(origin) != nrow(x)) {
      stop("`origin` must have 1 row or as many rows as `x` (", nrow(x),
           "), not ", nrow(origin), ".", call. = FALSE)
    }
  } else {
    if (length(origin) != 2) {
      stop("`origin` must be a 2-column matrix or a length-2 vector, not a ",
           "length-", length(origin), " vector.", call. = FALSE)
    }
    origin <- matrix(origin, nrow = nrow(x), ncol = 2, byrow = TRUE)
  }

  if (degrees) theta <- theta * pi / 180

  # https://www.wikiwand.com/en/Rotation_matrix

  rotated <- ((x - origin) %*%  matrix(c(cos(theta),
                                         -sin(theta),
                                         sin(theta),
                                         cos(theta)),
                                       nrow = 2, ncol = 2)) + origin
  dimnames(rotated) <- dimnames(x)
  rotated
}

#' Compute the angle of a vector
#'
#' @param x A length-2 vector: the point whose angle is wanted
#' @param origin A length-2 vector: the point from which the angle is measured
#' @param degrees Return the angle in degrees instead of radians?
#' @param allow_negative Return an angle between -pi and pi (-180 and 180
#'   degrees)? If `FALSE`, it is between 0 and 2 * pi (0 and 360 degrees).
#'
#' @return A length-1 vector
#' @export
#'
#' @examples
#' vector_angle(c(1,1))
#' vector_angle(c(1,1), degrees = TRUE)
vector_angle <- function(x, origin = c(0, 0), degrees = FALSE, allow_negative = FALSE) {
  if (length(x) != 2) {
    stop("`x` must be a length-2 vector, not length ", length(x), ".",
         call. = FALSE)
  }
  if (length(origin) != 2) {
    stop("`origin` must be a length-2 vector, not length ", length(origin),
         ".", call. = FALSE)
  }
  x_0 <- x - origin
  theta <- atan2(x_0[2], x_0[1])
  if (theta < 0 & !allow_negative) theta <- 2 * pi + theta
  if (degrees) theta <- theta * 180 / pi

  theta
}

# Writing a table as code ----

# Code that rebuilds a tab-separated table (the lines of a clipboard copy),
# with numbers rounded to `digits` and, if `as_matrix`, the first column as
# row names of a matrix
matrix_code <- function(lines, digits = 2, as_matrix = TRUE) {
  x <- readr::read_tsv(I(paste0(lines, collapse = "\n")),
                       show_col_types = FALSE)
  rn <- colnames(x)[1]
  # Round the numeric columns
  x[] <- lapply(x, \(v) {
    if (is.numeric(v)) formatC(v, digits = digits, format = "f") else v
  })
  x <- x %>%
    t() %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    apply(1, format) %>%
    apply(1, paste, collapse = "\t") %>%
    paste0(collapse = "\n")

  paste0('readr::read_tsv(I("\n',
         x,
         '"), show_col_types = FALSE)',
         ifelse(as_matrix,
                paste0(" |>\n\ttibble::column_to_rownames(\"",
                       rn,
                       "\") |>\n\tas.matrix()"),
                ""))
}
