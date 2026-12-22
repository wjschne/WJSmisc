test_that("rbeta_ms", {
  # mu between 0 and 1
  expect_error(rbeta_ms(mu = 2))
  expect_error(rbeta_ms(mu = 0))
  # sigma less than mu * (1 - mu)
  expect_error(rbeta_ms(sigma = 2))
  # equal mu if sigma = 0
  expect_equal(rbeta_ms(mu = 0.6, sigma = 0), 0.6)
  # between 0 and 1
  expect_true(all(dplyr::between(rbeta_ms(100, mu = 0.6, sigma = 0.2),0,1)))
})

test_that("x2z",{
  expect_equal(x2z(160, mu = 100, sigma = 15), 4)
})

test_that("multivariate_ci gives the univariate estimates", {
  out <- multivariate_ci(x = c(a = 130, b = 70), rxx = c(a = .92, b = .9),
                         mu = c(100, 100),
                         sigma = matrix(c(225, 90, 90, 225), 2))
  expect_equal(out$mu_univariate, c(127.6, 73))
  expect_equal(out$see_univariate, 15 * sqrt(c(.92, .9) * (1 - c(.92, .9))))
})

test_that("pthreshold gives the probability of exceeding a threshold", {
  expect_equal(pthreshold(x = .5, threshold = 1, rxx = .9), 0.9666235,
               tolerance = 1e-6)
})
