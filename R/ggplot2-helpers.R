#' Convert angles to ggplot2 hjust and vjust
#'
#' @param theta Angle in radians, or in degrees if `degrees = TRUE`
#' @param multiplier How far the label is from the point: 1 puts its edge at
#'   the point, and larger values move it farther away
#' @param degrees Is `theta` in degrees instead of radians?
#' @param as_degrees Old name of `degrees`; still works, with a warning once
#'   per session.
#'
#' @return numeric
#' @export
#'
#' @examples
#' library(ggplot2)
#' xy_ratio <- pi
#' tibble::tibble(theta = seq(0,2*pi, length.out = 9),
#'        y =  sin(theta),
#'        slope = cos(theta) * xy_ratio,
#'        text_angle = atan(slope) + pi / 2) |>
#'    ggplot(aes(theta,y)) +
#'      stat_function(fun = sin) +
#'      geom_point() +
#'      geom_label(aes(label = LETTERS[1:9],
#'                     vjust = angle2vjust(text_angle, multiplier = 1.5),
#'                     hjust = angle2hjust(text_angle, multiplier = 1.5)),
#'                 border.colour = NA,
#'                 label.padding = unit(1, "mm")) +
#'   scale_x_continuous(expression(theta),
#'                      breaks = seq(0,2*pi, length.out = 9),
#'                     labels = label_parsed(c("0", "frac(pi,4)", "frac(pi,2)",
#'                                              "frac(3 * pi,4)", "pi", "frac(5*pi,4)",
#'                                              "frac(3 * pi,2)", "frac(7*pi,4)", "2*pi"))) +
#'   scale_y_continuous(expression(sin(theta))) +
#'   coord_fixed(ratio = xy_ratio, clip = "off") +
#'   theme_minimal()
angle2vjust <- function(theta, multiplier = 1.5, degrees = FALSE, as_degrees) {
  degrees <- renamed_arg(degrees, as_degrees, missing(as_degrees),
                         "as_degrees", "degrees", "angle2vjust()")
  if (degrees) theta <- theta * pi / 180
  (((sin(theta + pi) + 1) / 2) - 0.5) * multiplier + 0.5
}

#' @export
#' @rdname angle2vjust
angle2hjust <- function(theta, multiplier = 1.5, degrees = FALSE, as_degrees) {
  degrees <- renamed_arg(degrees, as_degrees, missing(as_degrees),
                         "as_degrees", "degrees", "angle2hjust()")
  if (degrees) theta <- theta * pi / 180
  (((cos(theta + pi) + 1) / 2) - 0.5) * multiplier + 0.5
}

#' A wrapper for ggtext::geom_richtext
#'
#' @param mapping Aesthetic mapping made with [ggplot2::aes()]
#' @param label.margin Space around the label, as a [ggplot2::unit()]
#' @param label.padding Space between the text and the edge of the label, as a
#'   [ggplot2::unit()]
#' @param label.color Color of the label's border. `NA` draws no border.
#' @param fill Color of the label's background
#' @param text_size Font size of the plot's theme in points. The label is drawn
#'   at 80% of it, the size of ggplot2's axis labels (see [ggtext_size()]).
#' @param ... Additional arguments passed to [ggtext::geom_richtext()]
#'
#' @return ggtext::geom_richtext
#' @export
#'
#' @examples
#' library(ggplot2)
#' tibble::tibble(x = seq(4), y = x, l = LETTERS[x]) |>
#'   ggplot(aes(x,y)) +
#'   geom_point() +
#'   geom_richlabel(aes(label = l), hjust = 0) +
#'   theme_minimal()
geom_richlabel <- function(mapping,
                           label.margin = unit(2,"mm"),
                           label.padding = unit(.5,"mm"),
                           label.color = NA,
                           fill = "white",
                           text_size = 12,
                           ...) {
  ggtext::geom_richtext(
    mapping = mapping,
    label.margin = label.margin,
    label.padding = label.padding,
    label.color = label.color,
    fill = fill,
    size = ggtext_size(text_size),
    ...
  )
}

#' Convert ggplot theme font size to geom_text size
#'
#' @param base_size Font size of the theme in points
#' @param ratio Ratio of the text size to the theme's font size. By default .8,
#'   so that the text is the same size as ggplot2's axis labels.
#'
#' @return numeric vector
#' @export
#'
#' @examples
#'
#' ggtext_size(16)
ggtext_size <- function(base_size, ratio = 0.8) {
  ratio * base_size / 2.845276
}

#' Draw skewed axes in ggplot2
#'
#' @param theta Angle of the axis in radians
#' @param axis_title Title drawn just past the positive end of the axis, at
#'   `text_size`. It can have markdown (e.g., `"*X*"`). `NULL` draws no title.
#' @param draw_ticks Draw the tick marks?
#' @param draw_axis_text Draw the tick labels?
#' @param remove_origin Leave out the tick mark and label at the mean?
#' @param tick_height How far tick marks extend on each side of the axis, as a
#'   proportion of `sigma`
#' @param lwd Line width in mm, as in [ggplot2::geom_line()]. Tick marks are
#'   half as wide.
#' @param text_size Font size of the plot's theme in points. Tick labels are
#'   drawn at 80% of it, the size of ggplot2's axis labels (see
#'   [ggtext_size()]).
#' @param color Color of the lines and text
#' @param font_family font family (`NA` uses the theme's font)
#' @param mu Mean of the variable
#' @param sigma Standard deviation of the variable
#' @param tick_label_interval Distance between tick labels, in units of the
#'   variable
#' @param family Old name of `font_family`; still works, with a warning once
#'   per session.
#'
#' @return plot
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' library(ggplot2)
#' ggplot(data.frame(x = c(0,1), y = c(4,4))) +
#'   skewed_axis(pi / 2, axis_title = "*Y*") +
#'   skewed_axis(pi / 4, axis_title = "*Z*") +
#'   skewed_axis(0, axis_title = "*X*") +
#'   theme_void() +
#'   coord_equal()
skewed_axis <- function(theta,
                        axis_title = NULL,
                        draw_ticks = TRUE,
                        draw_axis_text = TRUE,
                        remove_origin = TRUE,
                        tick_height = .02,
                        lwd = .5,
                        text_size = 12,
                        color = "black",
                        font_family = NA,
                        mu = 0,
                        sigma = 1,
                        tick_label_interval = ifelse(sigma %% 3 == 0, 3, 2),
                        family) {
  family <- renamed_arg(font_family, family, missing(family),
                        "family", "font_family", "skewed_axis()")
  check_range(theta, "theta", lengths = 1)
  check_range(mu, "mu", lengths = 1)
  check_range(sigma, "sigma", low = 0, strict = TRUE, lengths = 1)
  ticks <- seq(-4 * sigma + mu, 4 * sigma + mu, sigma / 3)
  if (remove_origin)
    ticks <- ticks[ticks != mu]

  d_ticks <- cbind(x = ticks, y = mu) %>%
    rotate2dmatrix(theta, origin = c(mu, mu)) %>%
    tibble::as_tibble()

  p <- geom_line(data = d_ticks,
                 aes(.data$x, .data$y),
                 lwd = lwd,
                 color = color)

  u_ticks <- cbind(x = ticks, y = mu + tick_height * sigma) %>%
    rotate2dmatrix(theta, origin = c(mu, mu))

  l_ticks <- cbind(xend = ticks, yend = mu - tick_height * sigma) %>%
    rotate2dmatrix(theta, origin = c(mu, mu))

  d_tick_lines <- dplyr::bind_cols(u_ticks, l_ticks)


  if (draw_ticks) {
    p <- list(p,
              geom_segment(
                data = d_tick_lines,
                aes(
                  x = .data$x,
                  y = .data$y,
                  xend  = .data$xend,
                  yend = .data$yend
                ),
                lwd = lwd / 2,
                lty = 1,
                color = color
              ))


  }

  if (draw_axis_text) {
    tick_angle <-
      ifelse(theta > pi / 2, (theta - pi) * 180 / pi , theta * 180 / pi)
    tick_vjust <- ifelse(theta > pi / 2, 1, 1)

    tick_labels <-
      seq(-4 * sigma + mu, 4 * sigma + mu, tick_label_interval)
    if (remove_origin)
      tick_labels <- tick_labels[tick_labels != mu]

    d_labels <- cbind(x = tick_labels, y = mu) %>%
      rotate2dmatrix(theta, origin = c(mu, mu)) %>%
      tibble::as_tibble() |>
      dplyr::mutate(tick_labels = tick_labels)

    p <- list(
      p,
      ggtext::geom_richtext(
        data = d_labels,
        aes(x = .data$x, .data$y, label = .data$tick_labels),
        label.margin = unit(1.5, "mm"),
        label.color = NA,
        vjust = tick_vjust,
        angle = tick_angle,
        size = ggtext_size(text_size),
        color = color,
        family = family,
        label.padding = unit(0, "mm")
      )
    )
  }

  if (!is.null(axis_title)) {
    d_title <- cbind(x = mu + 4.4 * sigma, y = mu) %>%
      rotate2dmatrix(theta, origin = c(mu, mu)) %>%
      tibble::as_tibble() |>
      dplyr::mutate(axis_title = axis_title)

    p <- list(
      p,
      ggtext::geom_richtext(
        data = d_title,
        aes(x = .data$x, y = .data$y, label = .data$axis_title),
        label.color = NA,
        fill = NA,
        size = text_size / ggplot2::.pt,
        color = color,
        family = family,
        label.padding = unit(0, "mm")
      )
    )
  }
  p

}
