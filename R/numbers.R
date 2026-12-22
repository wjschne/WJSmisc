#' APA p-value rounding
#'
#' Formats p-values in APA style: no leading zero, `digits` decimals for
#' most values, `max_digits` decimals for small ones, and `"<.001"` (for
#' `max_digits = 3`) for smaller ones still.
#'
#' A p-value that would round to `alpha` with `digits` decimals, or to the
#' other side of `alpha`, gets `max_digits` decimals, so that the reported
#' value does not hide which side of `alpha` it is on: with the defaults,
#' .049 is shown as `".049"` rather than `".05"`, and .052 as `".052"`.
#' Only values from about .045 to .055 are affected.
#'
#' @param p numeric vector of probabilities, from 0 to 1 (`NA` gives `NA`)
#' @param inline Return LaTeX math for inline R Markdown, such as `"$p=.02$"`?
#' @param digits decimals shown for most p-values
#' @param max_digits decimals shown for p-values too small to show with
#'   `digits` (and for those near `alpha`); smaller ones are shown as
#'   `"<.001"` (for `max_digits = 3`)
#' @param alpha significance level whose side should not be hidden by
#'   rounding; `NULL` turns this off
#'
#' @details `pvalueAPA()` is the old name of `p_value_apa()`, and
#'   `mindigits` and `maxdigits` are the old names of `digits` and
#'   `max_digits`. They still work, with a warning once per session.
#' @return A character vector the same length as `p`.
#' @export
#'
#' @examples
#' p_value_apa(0.01111)
#' p_value_apa(c(.5, .049, .051, .0004))
#' p_value_apa(.049, inline = TRUE)
p_value_apa <- function(p, inline = FALSE, digits = 2, max_digits = 3,
                        alpha = .05) {
  if (!is.numeric(p)) {
    stop("`p` must be numeric.", call. = FALSE)
  }
  if (any(p < 0 | p > 1, na.rm = TRUE)) {
    stop("`p` must be between 0 and 1.", call. = FALSE)
  }
  if (length(p) == 0) return(character())

  # Decimals: digits, or max_digits for values too small to show with digits
  decimals <- ifelse(p > 0.5 * 10 ^ (-digits), digits, max_digits)
  decimals[is.na(decimals)] <- digits

  # Values that would round to alpha, or across it, get max_digits
  if (!is.null(alpha)) {
    shown <- rep(NA_real_, length(p))
    known <- !is.na(p)
    shown[known] <- as.numeric(formatC(p[known], digits, format = "f"))
    near <- abs(shown - alpha) < 1e-12 | ((p < alpha) != (shown < alpha))
    decimals[!is.na(near) & near & decimals == digits] <- max_digits
  }

  small <- !is.na(p) & p <= 0.5 * 10 ^ (-decimals)
  value <- mapply(\(x, d) formatC(x, d, format = "f"), p, decimals)
  bound <- formatC(10 ^ (-max_digits), max_digits, format = "f")
  out <- ifelse(small,
                paste0(ifelse(inline, "$p<", "<"), sub("^0\\.", ".", bound)),
                paste0(ifelse(inline, "$p=", ""), sub("^0\\.", ".", value)))
  if (inline) out <- paste0(out, "$")
  out[is.na(p)] <- NA_character_
  unname(out)
}

#' Format numeric probabilities as text labels
#'
#' @param p Numeric vector of probabilities
#' @param accuracy Value to round to (e.g., .01 for two decimals)
#' @param digits Number of digits to show, with more decimals for values near 0
#'   or 1 (e.g., .0012 and .9991 when `digits = 2`). Overrides `accuracy`.
#'   `NULL` uses `accuracy`.
#' @param max_digits Show values as 0 or 1 if they round to 0 or 1 at this many
#'   decimals. `NULL` does not do so.
#' @param remove_leading_zero Remove the leading zero?
#' @param round_zero_one Show values of exactly 0 and 1 as "0" and "1", without
#'   decimals?
#'
#' @return character vector, with missing values kept as `NA`
#' @export
#'
#' @examples
#' prob_label(seq(0,1, 0.1))
prob_label <- function(p,
                       accuracy = 0.01,
                       digits = NULL,
                       max_digits = NULL,
                       remove_leading_zero = TRUE,
                       round_zero_one = TRUE) {
  # NA alone is logical, which cannot be formatted as a number
  if (all(is.na(p))) storage.mode(p) <- "double"
  if (is.null(digits)) {
    l <- scales::number(p, accuracy = accuracy)
  } else {
    # Negative values get as many digits as positive ones
    p_abs <- abs(p)
    sig_digits <- abs(ceiling(log10(p_abs + p_abs / 1000000000)) - digits)
    # which() leaves out missing values, which cannot be used to assign
    pgt99 <- which(p_abs > 0.99)
    sig_digits[pgt99] <- abs(ceiling(log10(1 - p_abs[pgt99])) - digits + 1)
    power10 <- which(ceiling(log10(p_abs)) == log10(p_abs) &
                       -log10(p_abs) >= digits)
    sig_digits[power10] <- sig_digits[power10] - 1
    sig_digits[!is.finite(sig_digits)] <- 0
    l <- purrr::map2_chr(p,
                         sig_digits,
                         formatC,
                         format = "f",
                         flag = "#")

  }
  if (remove_leading_zero) l <- sub("^-0","-", sub("^0","", l))

  if (round_zero_one) {
    l[p == 0] <- "0"
    l[p == 1] <- "1"
    l[p == -1] <- "-1"
  }

  if (!is.null(max_digits)) {
    if (round_zero_one) {
      l[round(p, digits = max_digits) == 0] <- "0"
      l[round(p, digits = max_digits) == 1] <- "1"
      l[round(p, digits = max_digits) == -1] <- "-1"
    } else {
      l[round(p, digits = max_digits) == 0] <- paste0(".", paste0(rep("0", max_digits), collapse = ""))
      l[round(p, digits = max_digits) == 1] <- paste0("1.", paste0(rep("0", max_digits), collapse = ""))
      l[round(p, digits = max_digits) == -1] <- paste0("-1.", paste0(rep("0", max_digits), collapse = ""))
    }
  }

  l <- sub(pattern = "-", replacement = "\u2212", x = l)
  Encoding(l) <- "UTF-8"
  l[is.na(p)] <- NA

  dim(l) <- dim(p)
  l
}

#' Rounds proportions to significant digits both near 0 and 1, then converts to percentiles
#'
#' @param p probability
#' @param digits Number of digits to show, as in [proportion_round()]
#' @param remove_leading_zero If TRUE, remove leading zero
#' @param add_percent_character If TRUE, add percent character
#'
#' @return character vector, with missing values kept as `NA`
#' @export
#'
#' @examples
#' proportion2percentile(0.011111)
proportion2percentile <- function(p,
                                  digits = 2,
                                  remove_leading_zero = TRUE,
                                  add_percent_character = FALSE) {
  percentile <- 100 * proportion_round(p, digits = digits)
  p1 <- as.character(percentile)
  # Write very small values in full (0.00001, not 1e-05)
  scientific <- grepl("e", p1, fixed = TRUE)
  p1[scientific] <- vapply(percentile[scientific], format, "",
                           digits = 15, scientific = FALSE)
  if (remove_leading_zero) {
    p1 <- stringr::str_remove(p1, "^0")
  }

  if (add_percent_character) {
    p1 <- paste0(p1,"%")
  }

  p1 <- stringr::str_remove_all(p1, " ")
  p1[is.na(p)] <- NA
  p1
}

#' Rounds proportions to significant digits both near 0 and 1
#'
#' @param p Numeric vector of probabilities
#' @param digits Number of decimals to round to. Values near 0 or 1 keep more.
#'
#' @return numeric vector
#' @export
#'
#' @examples
#' proportion_round(0.01111)
proportion_round <- function(p, digits = 2) {
  p1 <- round(p, digits)
  lower_limit <- 0.95 * 10 ^ (-1 * digits)
  upper_limit <- 1 - lower_limit
  # which() leaves out missing values, which cannot be used to assign
  high <- which(p > upper_limit & p <= 1)
  low <- which(p < lower_limit & p >= 0)
  p1[high] <- 1 - signif(1 - p[high], digits - 1)
  p1[low] <- signif(p[low], digits - 1)
  p1
}

#' Remove leading zero from numbers
#'
#' @param x Vector of numbers
#' @param digits Number of decimals to show
#' @param ... Additional arguments passed to [formatC()]
#' @return vector of characters, with missing values kept as `NA`
#' @export
#'
#' @examples
#' remove_leading_zero(c(0.5,-0.2))
remove_leading_zero <- function(x, digits = 2, ...) {
  # NA alone is logical, which formatC() cannot format as a number
  if (all(is.na(x))) storage.mode(x) <- "double"
  l <- formatC(x, digits, format = "f", ...)
  l <- sub("^-0","-", sub("^0","",l))
  l[is.na(x)] <- NA
  l
}

#' Centering signed numbers
#'
#'
#' A wrapper function for the signs::signs function. It adds a space to the right side of negative numbers so that it appear as if the minus sign does not affect the number's centering.
#' @param x a numeric vector
#' @param space a character to be added to negative numbers (defaults to a UTF-8 figure space)
#' @param encoding type of encoding (defaults to UTF-8)
#' @param ... Additional arguments passed to [signs::signs()]
#'
#' @details
#' The labels use a true minus sign (U+2212) and, by default, a figure space
#' (U+2007). Graphics devices that use a single-byte encoding without these
#' characters, such as `pdf(encoding = "ISOLatin1")`, cannot draw them. The
#' default devices, [grDevices::cairo_pdf()], and the ragg devices can.
#'
#' @return a vector of numbers converted to characters, with missing values
#'   kept as `NA`
#' @export
#'
#' @examples
#' signs_centered(c(-2, -1, 0, 1, 2))
#'
#' # In these 2 plots, compare the centering of the negative numbers on the
#' # x-axis
#' if (interactive()) {
#'   library(ggplot2)
#'   d <- data.frame(x = -4:0, y = -4:0)
#'   print(ggplot(d, aes(x, y)))
#'   print(ggplot(d, aes(x, y)) +
#'     scale_x_continuous(labels = signs_centered))
#' }
signs_centered <- function(x, space = "\u2007", encoding = "UTF-8", ...) {
  # NA alone is logical, which signs() does not accept
  if (all(is.na(x))) storage.mode(x) <- "double"
  x_new <- paste0(signs::signs(x, ...), ifelse(x < 0, space, ""))
  Encoding(x_new) <- encoding
  x_new[is.na(x)] <- NA
  x_new
}
