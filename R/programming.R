#' Converts the default values of a function's arguments to variables and attaches them to the global environment
#'
#' @export
#' @param f Function
#' @return Attaches function arguments to global environment
#' @export
#'
#' @examples
#' my_function <- function(x, y = 2) x + y
#'
#' # Sets y to 2
#' attach_function(my_function)
#' y
#'
#' # Remove y from the global environment
#' rm(y, envir = globalenv())
attach_function <- function(f) {
  # Arguments with a default (those without one have an empty name)
  args <- Filter(function(a) !is.name(a), as.list(formals(f)))
  purrr::walk2(names(args), args, assign, envir = .GlobalEnv)
}

#' Create a counter that increments by 1
#'
#' Counts last until the R session ends. They are kept inside WJSmisc, so
#' clearing the workspace does not reset them; use `reset = TRUE`.
#'
#' @param x Name of the counter
#' @param reset Reset the counter to `start`?
#' @param start Starting value
#'
#' @return The counter's new value: `start` the first time and after a reset
#' @export
#'
#' @examples
#' # Default counter is called "main"
#' counter()
#' counter()
#' # Doing this is the same as counter()
#' counter("main")
#' # Reset main counter
#' counter(reset = TRUE)
#' counter()
#' # Reset main counter starting at 10
#' counter(reset = TRUE, start = 10)
#' counter()
#' # Create a different counter
#' counter("other_counter")
#' counter("other_counter")
#' counter("other_counter", reset = TRUE)
#' counter("other_counter")
#' # Default counter unaffected by new counter
#' counter()
counter <- function(x = "main",
                    reset = FALSE,
                    start = 1L) {
  x <- as.character(x)
  if (length(x) != 1 || is.na(x) || !nzchar(x)) {
    stop("`x` must be the name of one counter.", call. = FALSE)
  }
  is_new <- !exists(x, envir = counters, inherits = FALSE)
  value <- if (is_new || reset) start else counters[[x]] + 1L
  assign(x, value, envir = counters)
  value
}

#' Test if all the elements of one vector are a subset of another
#'
#' @param part a vector that should be a subset of the whole
#' @param whole a vector
#'
#' @details Needs the testthat package, which WJSmisc suggests but does not
#'   install.
#' @return if successful, an empty vector, if not, an failure message
#' @export
#'
#' @examples
#' if (requireNamespace("testthat", quietly = TRUE)) {
#'   testthat::test_that("is a subset", expect_subset(1:3, 1:10))
#' }
expect_subset <- function(part, whole) {
  check_package("testthat", "expect_subset()")
  # Elements of part that are not in whole, each once, keeping their type
  object <- unique(part[!part %in% whole])
  act <- testthat::quasi_label(rlang::enquo(object), arg = "object")

  act$n <- length(act$val)
  if (act$n == 0) {
    testthat::succeed()
    return(invisible(act$val))
  }

  message <- paste0("The first vector has elements not in the second vector: ", paste0(act$val, collapse = ", "))
  testthat::fail(message)
}

# Counts kept between calls ----

# The current value of each counter(), by name
counters <- new.env(parent = emptyenv())
