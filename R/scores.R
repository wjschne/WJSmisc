#' Generate a multivariate confidence interval for a set of scores
#'
#' @param x Vector of scores
#' @param rxx Vector of reliability coefficients from 0 to 1 (or 1, used for
#'   all scores)
#' @param mu Vector of means (or 1, used for all scores)
#' @param sigma Covariance matrix of the scores
#' @param ci Confidence level, between 0 and 1
#' @param variable_names Vector of names of the scores. By default, the names
#'   of `x`.
#' @param v_names Old name of `variable_names`; still works, with a warning
#'   once per session.
#'
#' @return data.frame
#' @export
#'
#' @examples
#' x_wisc <- c(
#'   vci = 130,
#'   vsi = 130,
#'   fri = 70,
#'   wmi = 130,
#'   psi = 130
#' )
#' rxx_wisc <- c(
#'   vci = .92,
#'   vsi = .92,
#'   fri = .93,
#'   wmi = .92,
#'   psi = .88
#'   )
#' # Correlations among the five indexes (lower triangle, by column)
#' R_wisc <- tri2cor(
#'   c(.59, .59, .53, .30, .62, .50, .36, .53, .31, .36),
#'   variable_names = c("vci", "vsi", "fri", "wmi", "psi"))
#'  multivariate_ci(
#'    x = x_wisc,
#'    rxx = rxx_wisc,
#'    mu = rep(100, 5),
#'    sigma = R_wisc * 225
#'  )
multivariate_ci <- function(x, rxx, mu, sigma, ci = .95,
                            variable_names = names(x), v_names) {
  v_names <- renamed_arg(variable_names, v_names, missing(v_names),
                         "v_names", "variable_names", "multivariate_ci()")
  k <- length(x)
  check_range(x, "x", allow_na = TRUE)
  check_range(rxx, "rxx", 0, 1, lengths = c(1, k))
  check_range(mu, "mu", lengths = c(1, k))
  check_range(ci, "ci", 0, 1, strict = TRUE, lengths = 1)
  check_square(sigma, "sigma")
  if (ncol(sigma) != k) {
    stop("`sigma` must be a ", k, " x ", k, " covariance matrix, with a row ",
         "and column for each score in `x`, not ", nrow(sigma), " x ",
         ncol(sigma), ".", call. = FALSE)
  }
  if (length(v_names) != k) {
    stop("`variable_names` must have ", k, " names, one for each score in ",
         "`x`, not ", length(v_names), ". By default, they are the names of ",
         "`x`.", call. = FALSE)
  }
  sigma_inverse <- invert(sigma, "`sigma`")

  v_observed <- paste0(v_names, "_observed")
  v_true <- paste0(v_names, "_true")
  v_all <- c(v_true, v_observed)
  sigma_true <- `diag<-`(sigma , rxx * diag(sigma))
  sigma_all <- `dimnames<-`(rbind(cbind(sigma_true, sigma_true),
                                  cbind(sigma_true, sigma)),
                            list(v_all,
                                 v_all))
  mu_univariate = rxx * (x - mu) + mu

  lower_p <- (1 - ci) / 2
  upper_p <- 1 - lower_p

  mu_conditional <- mu + sigma_true %*% sigma_inverse %*% (x - mu)
  sigma_conditional <-
    sigma_true - sigma_true %*% sigma_inverse %*% t(sigma_true)
  see_univariate <- sqrt(diag(sigma) * (rxx - rxx ^ 2))
  see_multivariate <- sqrt(diag(sigma_conditional))

  data.frame(
    score = v_names,
    x = x,
    rxx = rxx,
    mu_univariate = mu_univariate,
    see_univariate = see_univariate,
    mu_multivariate = mu_conditional,
    see_multivariate = see_multivariate,
    upper_univariate = stats::qnorm(upper_p, mu_univariate, see_univariate),
    lower_univariate = stats::qnorm(lower_p, mu_univariate, see_univariate),
    upper_multivariate = stats::qnorm(upper_p, mu_conditional, see_multivariate),
    lower_multivariate = stats::qnorm(lower_p, mu_conditional, see_multivariate)
  )


}

#' Probability a true score will be below a threshold
#'
#' @param x Observed score
#' @param threshold Score with which to compare the true score
#' @param rxx Reliability coefficient from 0 to 1
#' @param mu Population mean
#' @param sigma Population standard deviation
#'
#' @return probability
#' @export
#'
#' @examples
#' pthreshold(x = .5, threshold = 1, rxx = 0.9)
pthreshold <- function(x, threshold, rxx, mu = 0, sigma = 1) {
  check_range(rxx, "rxx", 0, 1, allow_na = TRUE)
  check_range(sigma, "sigma", low = 0, strict = TRUE, allow_na = TRUE)
  est_true <- (x - mu) * rxx + mu
  see <- sigma * sqrt(rxx - rxx ^ 2)
  z <- (threshold - est_true) / see
  stats::pnorm(z)
}

#' Random beta distribution with specified mean and sd
#'
#' @param n Number of data points
#' @param mu Mean of the beta distribution, between 0 and 1
#' @param sigma Standard deviation of the beta distribution, no larger than
#'   `sqrt(mu * (1 - mu))`
#'
#' @return a vector of numeric values
#' @export
#'
#' @examples
#' rbeta_ms(n = 5, mu = 0.8, sigma = 0.1)
rbeta_ms <- function(n = 1,
                     mu = 0.5,
                     sigma = 0.025) {
  check_range(mu, "mu")
  check_range(sigma, "sigma", low = 0)
  if (any(sigma == 0))
    return(rep(mu, n))

  # Check to make sure mu is between 0 and 1
  if (any(mu >= 1) | any(mu <= 0))
    stop("`mu` must be between 0 and 1 (not including 0 and 1).",
         call. = FALSE)
  # variance
  v <- sigma ^ 2
  # Check to make sure the variance is not impossibly large
  if (any(v > mu * (1 - mu)))
    stop("`sigma` is too large for `mu`: it must be no larger than ",
         "sqrt(mu * (1 - mu)).", call. = FALSE)

  # Hits
  a <- mu * ((mu * (1 - mu) / v) - 1)
  # Misses
  b <- (1 - mu) * a / mu
  # Random data
  stats::rbeta(n, a, b)
}

#' Convert x to a z-score
#'
#' @param x a numeric vector
#' @param mu Mean. By default, the mean of `x`.
#' @param sigma Standard deviation. By default, the standard deviation of `x`.
#' @return A numeric vector of z-scores, the same length as `x`.
#' @export
#'
#' @examples
#' x2z(160, mu = 100, sigma = 15)
#'
x2z <- function(x, mu = mean(x, na.rm = TRUE), sigma = stats::sd(x, na.rm = TRUE)) {
  check_range(x, "x", allow_na = TRUE)
  check_range(sigma, "sigma", low = 0, allow_na = TRUE)
  (x - mu) / sigma
}
