test_that("expect_subset", {
  expect_success(expect_subset(1:2, 1:3))
  expect_failure(expect_subset(1:12, 1:3))

})

test_that("counter counts by name and can be reset", {
  expect_equal(counter("test-counter", reset = TRUE), 1)
  expect_equal(counter("test-counter"), 2)
  expect_equal(counter("test-counter", reset = TRUE), 1)
  expect_equal(counter("test-counter-5", reset = TRUE, start = 5L), 5)
})

test_that("attach_function assigns default arguments", {
  f <- function(x, wjsmisc_test_y = 2) x
  withr::defer(rm("wjsmisc_test_y", envir = .GlobalEnv))
  attach_function(f)
  expect_equal(get("wjsmisc_test_y", envir = .GlobalEnv), 2)
  expect_false(exists("x", envir = .GlobalEnv, inherits = FALSE) &&
                 identical(get("x", envir = .GlobalEnv), quote(expr = )))
})

test_that("attach_function assigns only arguments with defaults", {
  f <- function(x, wjsmisc_test_a = 1, wjsmisc_test_b = "b") x
  withr::defer(rm(list = c("wjsmisc_test_a", "wjsmisc_test_b"),
                  envir = .GlobalEnv))
  attach_function(f)
  expect_equal(get("wjsmisc_test_a", envir = .GlobalEnv), 1)
  expect_equal(get("wjsmisc_test_b", envir = .GlobalEnv), "b")
})

test_that("expect_subset reports each missing element once, keeping its type", {
  expect_failure(expect_subset(c(1, 4, 4, 5), 1:3), "4, 5")
  expect_success(expect_subset(factor("a"), c("a", "b")))
})

test_that("counter leaves the global environment alone", {
  before <- ls(globalenv(), all.names = TRUE)
  withr::defer(rm("test-global", envir = counters))
  expect_equal(counter("test-global"), 1)
  expect_equal(counter("test-global"), 2)
  # Counters are independent, and a name can be a number
  expect_equal(counter(12345, reset = TRUE, start = 10), 10)
  expect_equal(counter("12345"), 11)
  expect_equal(counter("test-global"), 3)
  expect_equal(ls(globalenv(), all.names = TRUE), before)
  expect_error(counter(c("a", "b")), "`x` must be the name of one counter")
})
