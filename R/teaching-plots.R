#' IRT Plot Shiny App
#'
#' Opens a Shiny app that plots item response functions. Needs the shiny
#' package.
#' @return Called to run the app; returns when the app is closed. Nothing
#'   useful is returned.
#' @export
#' @examples
#' # Opens the app in a browser
#' if (interactive() && requireNamespace("shiny", quietly = TRUE)) {
#'   irt_plot_app()
#' }
irt_plot_app <- function() {
  check_package("shiny", "irt_plot_app()")
  shiny::runApp(appDir = system.file('shiny/irtplot', package='WJSmisc'))
}

#' @title Simple slopes plot
#' @description generates simple slopes plot from moderated regression equation
#' @param predictor_range a length 2 vector of the range of values to be plotted on the predictor variable, Default: c(-4, 4)
#' @param moderator_values a vector of moderator values to be plotted, Default: c(-1, 0, 1)
#' @param intercept the intercept of the regression equation, Default: 0
#' @param predictor_coef the regression coefficient for the predictor variable, Default: 0
#' @param moderator_coef the regression coefficient for the moderator variable, Default: 0
#' @param interaction_coef the interaction term coefficient, Default: 0
#' @param predictor_label the label for the predictor variable, Default: 'X'
#' @param criterion_label the label for the criterion (outcome) variable,
#'   Default: 'Y'
#' @param moderator_label the label for the moderator variable, Default: 'Moderator'
#' @details `modregplot()` is the old name of `plot_moderation()`. It still
#'   works, with a warning once per session.
#' @return a ggplot of the simple slopes
#' @examples
#' plot_moderation(
#'   predictor_range = c(-2, 2),
#'   moderator_values = c(Low = -1, High = 1),
#'   intercept = 6,
#'   predictor_coef = 2,
#'   moderator_coef = 0,
#'   interaction_coef = 1,
#'   predictor_label = "Psychopathy",
#'   criterion_label = "Aggression",
#'   moderator_label = "Impulsivity"
#' )
#' @export
plot_moderation <- function(predictor_range = c(-4,4),
                            moderator_values = c(-1,0,1),
                            intercept = 0,
                            predictor_coef = 0,
                            moderator_coef = 0,
                            interaction_coef = 0,
                            predictor_label = "X",
                            criterion_label = "Y",
                            moderator_label = "Moderator") {
  d <- tidyr::crossing(x = predictor_range,
                       m = moderator_values)
  d <- dplyr::mutate(
    d,
    xm = .data$x * .data$m,
    yhat = intercept +
      .data$x * predictor_coef +
      .data$m * moderator_coef +
      .data$xm * interaction_coef
  )

  if (is.null(names(moderator_values))) {
    d <- dplyr::mutate(
      d,
      m = factor(.data$m)
    )
  } else {
    d <- dplyr::mutate(
      d,
      m = factor(.data$m,
                 levels = moderator_values,
                 labels = names(moderator_values))
    )
  }


  ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$yhat, color = .data$m)) +
    ggplot2::geom_line() +
    ggplot2::labs(x = predictor_label,
                  y = criterion_label,
                  color = moderator_label)

}

#' Plot a normal distribution shading below x
#'
#' @export
#' @param x Number at which to divide the normal distribution
#' @param mu mean of normal distribution
#' @param sigma standard deviation of normal distribution
#' @param below If TRUE, shade lower portion of normal distribution
#' @param show_proportion If TRUE, display proportions
#' @param show_x If TRUE, display x value
#' @param show_param If TRUE, display mean and standard deviation
#' @param text_size Base text size in points
#' @param font_family Font family
#' @param shade_fill Color of shaded region
#' @details `plotnorm()` is the old name of `plot_norm()`. It still works,
#'   with a warning once per session.
#' @return A ggplot object of the normal curve with the region below (or
#'   above) `x` shaded.
#' @import ggplot2
#' @examples
#' plot_norm(90, 100, 15)
plot_norm <- function(x = 0,
                      mu = 0,
                      sigma = 1,
                      below = TRUE,
                      show_proportion = TRUE,
                      show_x = TRUE,
                      show_param = TRUE,
                      text_size = 14,
                      font_family = "sans",
                      shade_fill = "royalblue") {
  check_range(x, "x", lengths = 1)
  check_range(mu, "mu", lengths = 1)
  check_range(sigma, "sigma", low = 0, strict = TRUE, lengths = 1)
  dx <- round(x,2)
  p <- ggplot(data.frame(x = c(mu - 4 * sigma, mu + 4 * sigma)), aes(x)) +
    stat_function(fun = stats::dnorm,
                  args = list(mean = mu,sd = sigma),
                  geom = "area",
                  col = NA,
                  fill = "gray",
                  n = 1001) +
    stat_function(fun = stats::dnorm,
                  args = list(mean = mu,sd = sigma),
                  xlim = c(ifelse(below,mu - 4 * sigma,x),
                           ifelse(below,x,mu + 4 * sigma)),
                  geom = "area",
                  fill = shade_fill,
                  col = NA,
                  n = 1001) +
    theme_classic(base_family = font_family,
                  base_size = text_size,
                  base_line_size = .25) +
    theme(axis.title.y = element_blank(),
          axis.text.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.line.y = element_blank()) +
    labs(x = NULL, y = NULL) +
    scale_x_continuous(breaks = seq(-4, 4) * sigma + mu, labels = label_parsed)
  if (show_proportion) {
    p <-  p +
      annotate(
        "text",
        x,
        0.05 * stats::dnorm(mu, mu, sigma),
        label = paste("P(italic(x)<", dx, ")=='", prob_label(stats::pnorm(x, mu, sigma)), "'"),
        parse = TRUE,
        hjust = 1.05,
        family = font_family,
        size = text_size * 5 / 14
      ) +
      annotate(
        "text",
        x,
        0.05 * stats::dnorm(mu, mu, sigma),
        label = paste("P(italic(x)>", dx, ")=='", prob_label(1 - stats::pnorm(x, mu, sigma)), "'"),
        parse = TRUE,
        hjust = -0.05,
        family = font_family,
        size = text_size * 5 / 14
      )
  }

  if (show_x) {
    p <- p +
      annotate(
        geom = "text",
        x = x,
        y = 0,
        label = paste("italic(x) == ",dx),
        vjust = 1.1,
        parse = TRUE,
        family = font_family,
        size = text_size * 5 / 14)
  }

  if (show_param) {
    p <- p +
      annotate(
        geom = "text",
        x = mu,
        y = stats::dnorm(mu,mu,sigma),
        label = paste("mu==",mu),
        vjust = -.1,
        parse = TRUE,
        family = font_family,
        size = text_size * 5 / 14) +
      annotate(
        geom = "text",
        x = mu + sigma / 2,
        y = stats::dnorm(mu + sigma, mu, sigma),
        label = paste("sigma==", sigma),
        vjust = -.3,
        parse = TRUE,
        family = font_family,
        size = text_size * 5 / 14) +
      annotate(
        geom = "segment",
        x = mu,
        y = stats::dnorm(mu + sigma, mu, sigma),
        xend = mu + sigma,
        yend = stats::dnorm(mu + sigma, mu, sigma),
        arrow = arrow(length = unit(0.015, "npc")))

  }
  p
}
