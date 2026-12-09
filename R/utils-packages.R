# Suggested packages ----

# Whether a suggested package is installed; a function of its own so tests
# can pretend it is missing
has_package <- function(pkg) requireNamespace(pkg, quietly = TRUE)

# Stop with a clear error if a suggested package that `fn` needs is not
# installed (DEP-1)
check_package <- function(pkg, fn) {
  if (!has_package(pkg)) {
    stop(fn, " needs the ", pkg, " package. Install it with ",
         "install.packages(\"", pkg, "\").", call. = FALSE)
  }
  invisible(TRUE)
}
