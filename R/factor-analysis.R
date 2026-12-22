#' Make latent variable indicators with rbeta_ms function
#'
#' @param latent Name of the latent variable
#' @param indicators Vector of indicator names. `NULL` makes `k` names from
#'   `latent` (e.g., g_1, g_2, g_3).
#' @param mu Mean of the standardized coefficients, between 0 and 1
#' @param sigma Standard deviation of the standardized coefficients
#' @param k Number of indicator variables. Not used if `indicators` is given.
#' @param digits Number of decimals in the coefficients
#'
#' @return lavaan code for latent variable assignment
#' @export
#'
#' @examples
#' make_indicators("depression", mu = 0.8, sigma = 0.05, k = 4)
make_indicators <- function(latent, indicators = NULL, mu = 0.8, sigma = 0.05, k = 3, digits = 3) {
  if (length(latent) != 1) {
    stop("`latent` must be one name, not ", length(latent), ".", call. = FALSE)
  }
  check_number(k, "k", at_least = 1, whole = TRUE)
  if (is.null(indicators)) indicators <- paste0(latent,"_",1:k)
  check_range(mu, "mu", 0, 1, lengths = c(1, length(indicators)))
  check_range(sigma, "sigma", low = 0, lengths = c(1, length(indicators)))
  if (length(mu) == 1) mu <- rep(mu, length(indicators))
  if (length(sigma) == 1) sigma <- rep(sigma, length(indicators))

  loadings <- round(purrr::pmap_dbl(list(mu = mu,sigma = sigma), rbeta_ms), digits = digits)
  ll <- paste0(loadings," * ", indicators, collapse = " + ")
  paste0(latent, " =~ ", ll)
}

#' ggplot of parallel analysis from the psych package
#'
#' @details
#' The number of factors (or components) comes from [psych::fa.parallel()]. It
#' counts the observed eigenvalues, from the first, that are above the 95th
#' percentile of the simulated eigenvalues (set with `quant`). The line for
#' simulated data shows their mean, which is lower, so observed eigenvalues
#' after the last suggested factor can still be above the line.
#'
#' @param d data to be analyzed
#' @param fm Factoring method passed to [psych::fa.parallel()]
#' @param factor_based Base the analysis on factors? If `FALSE`, it is based on
#'   principal components.
#' @param vcolors Vector of 2 colors for the lines
#' @param font_family Font family
#' @param ... Additional arguments passed to [psych::fa.parallel()]
#' @return A ggplot object comparing the observed eigenvalues with those from
#'   simulated data, titled with the suggested number of factors or components.
#' @importFrom rlang .data
#' @import ggplot2
#' @export
#'
#' @examples
#' d <- psych::bfi[,1:25]
#' parallel_analysis(d)
parallel_analysis <- function(d,
                              fm = "pa",
                              factor_based = TRUE,
                              vcolors = c("firebrick", "royalblue"),
                              font_family = "sans",
                              ...) {
  invisible(utils::capture.output( pa <- psych::fa.parallel(d, fm = fm, plot = FALSE, ...)))
  if (factor_based) {
    unit_name <- "factor"
    x <- pa$nfact
    y <- pa$fa.values[pa$nfact]
    df <- tibble::tibble(`Observed Data` = pa$fa.values,
                         `Simulated Data` = pa$fa.sim,
                         Factors = seq_along(pa$fa.values))
  } else {
    unit_name <- "component"
    x <- pa$ncomp
    y <- pa$pc.values[pa$ncomp]
    df <- tibble::tibble(`Observed Data` = pa$pc.values,
                         `Simulated Data` = pa$pc.sim,
                         Factors = seq_along(pa$pc.values))
  }



  df %>%
    tidyr::gather("Type", "Eigenvalues", -"Factors") %>%
    ggplot(aes(.data$Factors,
               .data$Eigenvalues,
               color = .data$Type)) +
    geom_line() +
    geom_point() +
    theme_minimal(base_family = font_family) +
    scale_color_manual(NULL, values = vcolors) +
    scale_x_continuous(ifelse(factor_based, "Factors", "Components"),
                       minor_breaks = NULL,
                       breaks = seq_along(pa$fa.values)) +
    scale_y_continuous("Eigenvalues") +
    theme(
      plot.title.position = "plot",
      legend.position = c(1, 1),
      legend.justification = c(1, 1),
      legend.background = element_rect(fill = "white", color = NA)
    ) +
    annotate(
      "text",
      x = x + 0.05,
      y = y,
      label = paste("Last suggested", unit_name),
      hjust = 0,
      vjust = -0.5,
      family = font_family
    ) +
    annotate("point",
             x = x,
             y = y,
             size = 2) +
    ggtitle(paste0("Parallel analysis (based on ",
                   ifelse(factor_based, "factor analysis",
                          "principal component analysis"),
                   ") suggests ", x, " ", unit_name,
                   ifelse(x == 1, "", "s"), "."))
}

#' Create a plot of factor loadings
#'
#' @export
#' @param f Output of [psych::fa()] or a similar psych function
#' @param font_family Font family
#' @param text_size Text size in points
#' @param loading_text_size Size of the loadings and factor correlations in
#'   points. By default, 80% of `text_size`.
#' @param factor_names names of the factors, in the order of the columns of
#'   `f$loadings` (which psych may reorder, e.g., MR2, MR1, MR3). By default,
#'   the names of those columns.
#' @param nudge_loadings How far to move the numbers to the right, as a
#'   proportion of a column's width.
#' @param font_size Old name of `text_size`; still works, with a warning once
#'   per session.
#' @details Needs the forcats package. Oblique rotations in [psych::fa()]
#'   (including its default, oblimin) need the GPArotation package.
#' @return For a model with one factor or an orthogonal rotation (e.g.,
#'   varimax), a ggplot object of the loadings. For correlated factors, a
#'   patchwork object with the loadings above the factor correlations.
#' @import patchwork
#' @import ggplot2
#' @importFrom rlang .data
#' @examples
#' if (requireNamespace("forcats", quietly = TRUE) &&
#'     requireNamespace("GPArotation", quietly = TRUE)) {
#'   fit <- psych::fa(psych::bfi[, 1:10], nfactors = 2)
#'   plot_loading(fit)
#' }
plot_loading <- function(f,
                         font_family = "sans",
                         text_size = 14,
                         loading_text_size = text_size * .8,
                         factor_names = colnames(f$loadings),
                         nudge_loadings = 0.05,
                         font_size) {
  # Set before loading_text_size's default is used, which depends on it
  text_size <- renamed_arg(text_size, font_size, missing(font_size),
                           "font_size", "text_size", "plot_loading()")
  font_size <- text_size
  check_package("forcats", "plot_loading()")

  if (!is.list(f) || is.null(f$loadings) || is.null(f$factors)) {
    stop("`f` must be the output of psych::fa() or a similar function from ",
         "the psych package.", call. = FALSE)
  }

  # Name the columns before factor_names' default is used, which reads them
  if (is.null(colnames(f$loadings))) {
    colnames(f$loadings) <- paste0("f", seq(1, ncol(f$loadings)))
  }
  if (length(factor_names) != ncol(f$loadings)) {
    stop("`factor_names` must have ", ncol(f$loadings), " names, one for each ",
         "factor, not ", length(factor_names), ".", call. = FALSE)
  }
  factor_names <- stringr::str_replace_all(factor_names, "_", "\n")

  d_factor_names <- tibble::tibble(Factor = colnames(f$loadings),
                                   Factor_labels = factor_names) %>%
    dplyr::mutate(Factor_labels = forcats::fct_inorder(.data$Factor_labels))

  p1 <- f %>%
    psych::fa.sort() %>%
    `[[`("loadings") %>%
    unclass() %>%
    tibble::as_tibble(rownames = "Test", .name_repair = "unique") %>%
    dplyr::mutate(Test = forcats::fct_infreq(.data$Test) %>% forcats::fct_rev()) %>%
    tidyr::pivot_longer(-"Test", names_to = "Factor", values_to = "Loadings", ) %>%
    dplyr::mutate(Test = forcats::fct_inorder(.data$Test) %>% forcats::fct_rev()) %>%
    dplyr::arrange(.data$Test) %>%
    dplyr::left_join(d_factor_names, by = "Factor") %>%
    ggplot(aes(.data$Factor_labels, .data$Test)) +
    geom_tile(aes(fill = .data$Loadings)) +
    geom_text(aes(label = prob_label(.data$Loadings)),
              family = font_family,
              hjust = 1,
              nudge_x = nudge_loadings,
              size = ggtext_size(loading_text_size, ratio = 1)) +
    scale_fill_gradient2(low = "firebrick", mid = "white", high = "royalblue", midpoint = 0, limits = c(-1,1)) +
    scale_x_discrete(expand = expansion()) +
    theme_minimal(base_family = font_family, base_size = font_size) +
    labs(x = NULL, y = NULL) +
    theme(legend.position = "none", panel.grid = element_blank(), plot.title = element_text(family = font_family, size = font_size)) +
    ggtitle(paste0("Factor Loadings", ifelse(any(abs(f$loadings) > 1), " (Heywood case detected)","")))

  # Orthogonal rotations have no factor correlations to show
  if (f$factors == 1 || is.null(f$Phi)) p1 else {
    # Factor correlations, one row per factor
    phi <- f$Phi
    diag(phi) <- 1
    p2 <- tibble::tibble(Factor = colnames(phi), tibble::as_tibble(phi)) %>%
      tidyr::gather(key = "f", value = "r", -"Factor") %>%
      dplyr::left_join(d_factor_names, by = "Factor") %>%
      dplyr::mutate(Factor_col = forcats::fct_rev(.data$Factor_labels)) %>%
      dplyr::select(-"Factor_labels") %>%
      dplyr::left_join(
        d_factor_names %>%
          dplyr::rename(f = "Factor"), by = "f") %>%
      dplyr::rename(Factor_row = "Factor_labels") %>%
      dplyr::mutate(Factor_col = forcats::fct_relabel(.data$Factor_col, stringr::str_replace_all, pattern = "\n", " ")) %>%
      ggplot(aes(.data$Factor_row, .data$Factor_col)) +
      geom_tile(aes(fill = .data$r)) +
      geom_text(aes(label = prob_label(.data$r)),
                family = font_family,
                size = ggtext_size(loading_text_size, ratio = 1),
                hjust = 1,
                nudge_x = nudge_loadings) +
      scale_fill_gradient2(
        low = "firebrick",
        mid = "white",
        high = "royalblue",
        midpoint = 0,
        limits = c(-1,1)) +
      scale_x_discrete(expand = expansion()) +
      theme_minimal(base_family = font_family, base_size = font_size) +
      theme(legend.position = "none", panel.grid = element_blank(), plot.title = element_text(family = font_family, size = font_size)) +
      labs(x = NULL, y = NULL) +
      ggtitle("Factor Correlations")


    p1 + p2 + patchwork::plot_layout(ncol = 1, heights = c(nrow(f$loadings) / ncol(f$loadings), 1))
  }


}
