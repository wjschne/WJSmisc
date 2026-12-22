# Old names of renamed functions ----
#
# Each old name keeps its original arguments, forwards to the new function,
# and warns once per session that it was renamed (NAME-5, ARG-7).

#' @rdname latex_array
#' @param includenames Old name of `include_names`.
#' @export
latexarray <- function(M,
                       left = "",
                       right = "",
                       env = "array",
                       includenames = TRUE,
                       align = NULL,
                       lines = TRUE) {
  warn_renamed("latexarray()", "latex_array()")
  latex_array(M, left = left, right = right, env = env,
              include_names = includenames, align = align, lines = lines)
}

#' @rdname plot_moderation
#' @export
modregplot <- function(predictor_range = c(-4,4),
                       moderator_values = c(-1,0,1),
                       intercept = 0,
                       predictor_coef = 0,
                       moderator_coef = 0,
                       interaction_coef = 0,
                       predictor_label = "X",
                       criterion_label = "Y",
                       moderator_label = "Moderator") {
  warn_renamed("modregplot()", "plot_moderation()")
  plot_moderation(predictor_range = predictor_range,
                  moderator_values = moderator_values,
                  intercept = intercept,
                  predictor_coef = predictor_coef,
                  moderator_coef = moderator_coef,
                  interaction_coef = interaction_coef,
                  predictor_label = predictor_label,
                  criterion_label = criterion_label,
                  moderator_label = moderator_label)
}

#' @rdname plot_norm
#' @export
plotnorm <- function(x = 0,
                     mu = 0,
                     sigma = 1,
                     below = TRUE,
                     show_proportion = TRUE,
                     show_x = TRUE,
                     show_param = TRUE,
                     text_size = 14,
                     font_family = "sans",
                     shade_fill = "royalblue") {
  warn_renamed("plotnorm()", "plot_norm()")
  plot_norm(x = x, mu = mu, sigma = sigma, below = below,
            show_proportion = show_proportion, show_x = show_x,
            show_param = show_param, text_size = text_size,
            font_family = font_family, shade_fill = shade_fill)
}

#' @rdname p_value_apa
#' @param mindigits Old name of `digits`.
#' @param maxdigits Old name of `max_digits`.
#' @export
pvalueAPA <- function(p, inline = FALSE, mindigits = 2, maxdigits = 3) {
  warn_renamed("pvalueAPA()", "p_value_apa()")
  p_value_apa(p, inline = inline, digits = mindigits, max_digits = maxdigits)
}

# Warnings about old names ----

# Old names (and other changes to arguments) that have already warned in this
# session
renamed_warned <- new.env(parent = emptyenv())

# Warn, once per session, that a function or argument was renamed. For an
# argument, `fn` names the function it belongs to.
warn_renamed <- function(old, new, fn = NULL) {
  key <- paste0(fn, "::", old)
  if (isTRUE(renamed_warned[[key]])) return(invisible(FALSE))
  assign(key, TRUE, envir = renamed_warned)
  where <- if (is.null(fn)) "" else paste0("In ", fn, ", ")
  warning(where, "`", old, "` was renamed `", new, "` in WJSmisc 0.4.0. ",
          "The old name still works; this warning appears once per session.",
          call. = FALSE)
  invisible(TRUE)
}

# The value of a renamed argument: the old one if the caller supplied it
# (with a warning), otherwise the new one. If the caller supplied both, stop:
# when an old name is used, arguments given by position move up by one, so
# the new name may hold a value meant for the next argument.
renamed_arg <- function(new_value, old_value, old_missing, old, new, fn) {
  if (old_missing) return(new_value)
  # Ask in the calling function, where an argument left at its default counts
  # as missing
  new_missing <- eval(call("missing", as.name(new)), parent.frame())
  if (!new_missing) {
    stop("In ", fn, ", `", old, "` was renamed `", new, "`, and both have a ",
         "value. Use `", new, "` instead of `", old, "`, or name the other ",
         "arguments too.", call. = FALSE)
  }
  warn_renamed(old, new, fn)
  old_value
}
