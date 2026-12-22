# Checks of arguments ----
#
# Each check stops with an error that names the argument (COND-2, COND-3).

# Stop unless `x`, the argument called `name`, is one number that is large
# enough
check_number <- function(x, name, at_least = 0, whole = FALSE) {
  ok <- is.numeric(x) && length(x) == 1 && is.finite(x) && x >= at_least &&
    (!whole || x == round(x))
  if (!ok) {
    stop("`", name, "` must be one ", if (whole) "whole ", "number, ",
         at_least, " or more.", call. = FALSE)
  }
}

# Stop unless every value of `x`, the argument called `name`, is a number from
# `low` to `high`, or strictly between them if `strict`. `lengths` are the
# lengths allowed (NULL for any). Missing values pass if `allow_na`, and values
# outside the limits by no more than `tolerance`.
check_range <- function(x, name, low = -Inf, high = Inf, strict = FALSE,
                        lengths = NULL, allow_na = FALSE, tolerance = 0) {
  limits <- if (is.finite(low) && is.finite(high)) {
    paste0(" between ", low, " and ", high,
           if (strict) paste0(" (not including ", low, " and ", high, ")"))
  } else if (is.finite(low)) {
    if (strict) paste(" greater than", low) else paste0(" ", low, " or more")
  }

  is_number <- is.numeric(x) || (is.logical(x) && all(is.na(x)))
  if (!is_number) {
    stop("`", name, "` must be numeric, not ", class(x)[1], ".", call. = FALSE)
  }
  if (!is.null(lengths) && !length(x) %in% lengths) {
    stop("`", name, "` must have ", paste(unique(lengths), collapse = " or "),
         if (identical(as.numeric(unique(lengths)), 1)) " value" else " values",
         ", not ", length(x), ".", call. = FALSE)
  }
  if (!allow_na && anyNA(x)) {
    stop("`", name, "` must not have missing values.", call. = FALSE)
  }
  outside <- if (strict) x <= low | x >= high else {
    x < low - tolerance | x > high + tolerance
  }
  if (any(outside, na.rm = TRUE)) {
    stop("`", name, "` must be", limits, ", not ",
         format(x[which(outside)[1]]), ".", call. = FALSE)
  }
}

# Stop unless `x`, the argument called `name`, is a square matrix of numbers
check_square <- function(x, name) {
  if (!is.matrix(x) || !(is.numeric(x) || all(is.na(x)))) {
    stop("`", name, "` must be a matrix of numbers",
         if (is.data.frame(x)) ". Convert the data frame with as.matrix()",
         ".", call. = FALSE)
  }
  if (nrow(x) != ncol(x)) {
    stop("`", name, "` must be a square matrix, not ", nrow(x), " x ",
         ncol(x), ".", call. = FALSE)
  }
}

# Invert `x`, the matrix described by `what`, with a clear error if it has no
# inverse
invert <- function(x, what) {
  if (anyNA(x)) {
    stop(what, " must not have missing values.", call. = FALSE)
  }
  tryCatch(solve(x), error = function(e) {
    stop(what, " cannot be inverted. A variable may be repeated or be a ",
         "combination of the others.", call. = FALSE)
  })
}
