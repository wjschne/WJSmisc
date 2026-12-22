#' Converts a correlation matrix to a partial correlation matrix
#'
#' @param R correlation matrix
#'
#' @return Partial correlation matrix
#' @export
#'
#' @examples
#' R <- tri2cor(rep(.6, 3), variable_names = LETTERS[1:3])
#' cor2pcor(R)
cor2pcor <- function(R) {
  check_square(R, "R")
  K <- invert(R, "`R`")
  P <- stats::cov2cor(K) * -1
  diag(P) <- 1
  P
}

#' Generate correlation ellipse data
#'
#' @param r Correlation coefficient
#' @param mu Vector of 2 means (or 1, used for both)
#' @param sigma Vector of 2 standard deviations (or 1, used for both)
#' @param ci Proportion of data the ellipse covers, between 0 and 1
#' @param split_x Value of x at which to split the ellipse into groups. `NULL`
#'   does not split it by x.
#' @param split_y Value of y at which to split the ellipse into groups. `NULL`
#'   does not split it by y.
#' @param n_points Number of points to draw the ellipse with
#' @param mean,sd,p Old names of `mu`, `sigma`, and `ci`; still work, with
#'   a warning once per session.
#'
#' @return A data frame of points on the ellipse, with columns `x` and `y`.
#'   If `split_x` or `split_y` is given, a character column `group` says
#'   which part of the split ellipse each point belongs to (`"1"` to `"4"`),
#'   and points are added along the split lines so each part can be drawn as
#'   its own polygon.
#' @export
#'
#' @examples
#' library(ggplot2)
#' cor_ellipse(r = .75) |>
#'   ggplot(aes(x,y)) +
#'   geom_polygon() +
#'   coord_equal()
#' cor_ellipse(r = .75, split_x = 1, split_y = 0) |>
#'   ggplot(aes(x,y)) +
#'   geom_polygon(aes(fill = group)) +
#'   coord_equal()
cor_ellipse <- function(r = 0,
                        mu = c(0,0),
                        sigma = c(1,1),
                        ci = 0.95,
                        split_x = NULL,
                        split_y = NULL,
                        n_points = 10000,
                        mean,
                        sd,
                        p) {
  mu <- renamed_arg(mu, mean, missing(mean), "mean", "mu", "cor_ellipse()")
  sigma <- renamed_arg(sigma, sd, missing(sd), "sd", "sigma", "cor_ellipse()")
  ci <- renamed_arg(ci, p, missing(p), "p", "ci", "cor_ellipse()")

  check_range(r, "r", lengths = 1)
  if (r > 1 | r < -1)
    stop("`r` must be a correlation between -1 and 1, not ", r, ".",
         call. = FALSE)
  if (length(mu) == 1)
    mu <- rep(mu, 2)
  if (length(mu) != 2)
    stop("`mu` must have 1 or 2 values, not ", length(mu), ".",
         call. = FALSE)
  if (length(sigma) == 1)
    sigma <- rep(sigma, 2)
  if (length(sigma) != 2)
    stop("`sigma` must have 1 or 2 values, not ", length(sigma), ".",
         call. = FALSE)
  check_range(sigma, "sigma", low = 0)
  check_range(ci, "ci", 0, 1, strict = TRUE, lengths = 1)
  # Covariance matrix
  cov_matrix <- diag(sigma) %*% matrix(c(1,r,r,1),2,2) %*% diag(sigma)
  # Eigenvalues
  eigen.info <- eigen(cov_matrix)

  # Angle of rotation
  theta <- atan(eigen.info$vectors[1] / eigen.info$vectors[2])
  # lengths of semi-major and semi-minor axes
  lengths <- sqrt(eigen.info$values * stats::qchisq(ci, 2))
  a = lengths[1]
  b = lengths[2]

  # radians of points
  t = seq(0,2 * pi, length.out = n_points)

  # Create points for ellipse
  d <- data.frame(
    y = a * cos(theta) * cos(t) - b * sin(theta) * sin(t) + mu[2],
    x = a * sin(theta) * cos(t) + b * cos(theta) * sin(t) + mu[1]
  )

  # If x and y are both split
  if (!is.null(split_x) & !is.null(split_y)) {
    lx <- d[, "x"] < split_x
    ly <- d[, "y"] < split_y
    ux <- d[, "x"] >= split_x
    uy <- d[, "y"] >= split_y

    d[ux & uy, "group"] <- "1"
    d[lx & uy, "group"] <- "2"
    d[ux & ly, "group"] <- "4"
    d[lx & ly, "group"] <- "3"

    d1 <- d
    d1[d1[, "group"] != "1", "x"] <- min(d1[d1[, "group"] == "1", "x"])
    d1[d1[, "group"] != "1", "y"] <- min(d1[d1[, "group"] == "1", "y"])
    d1[, "group"] <- "1"
    d1 <- unique(d1)

    d2 <- d
    d2[d2[, "group"] != "2", "x"] <- max(d2[d2[, "group"] == "2", "x"])
    d2[d2[, "group"] != "2", "y"] <- min(d2[d2[, "group"] == "2", "y"])
    d2[, "group"] <- "2"
    d2 <- unique(d2)

    d3 <- d
    d3[d3[, "group"] != "3", "x"] <- max(d3[d3[, "group"] == "3", "x"])
    d3[d3[, "group"] != "3", "y"] <- max(d3[d3[, "group"] == "3", "y"])
    d3[, "group"] <- "3"
    d3 <- unique(d3)

    d4 <- d
    d4[d4[, "group"] != "4", "x"] <- min(d4[d4[, "group"] == "4", "x"])
    d4[d4[, "group"] != "4", "y"] <- max(d4[d4[, "group"] == "4", "y"])
    d4[, "group"] <- "4"
    d4 <- unique(d4)
    d <- rbind(d1,d2,d3, d4)
  }

  # If x is split but not y
  if (!is.null(split_x) & is.null(split_y)) {
    d[,"group"] <- as.character((d[, "x"] > split_x) + 1)
    nd <- d[d[, "group"] == 2,]
    if (nrow(nd) > 0) {
      nd1 <- nd[(nd[, "y"] > mu[2]) & nd[, "x"] == min(nd[, "x"]), ]
      nd2 <- nd[(nd[, "y"] < mu[2]) & nd[, "x"] == min(nd[, "x"]), ]
      nd <- rbind(nd1, nd2)
      nd[,"group"] <- 1
      d <- rbind(d, nd)
    }
  }

  # If y is split but not x
  if (is.null(split_x) & !is.null(split_y)) {
    d[,"group"] <- as.character((d[, "y"] > split_y) + 1)
    nd <- d[d[, "group"] == 2,]
    if (nrow(nd) > 0) {
      nd1 <- nd[(nd[,"x"] > mu[1]) & (nd[, "y"] == min(nd[, "y"])),]
      nd2 <- nd[(nd[,"x"] < mu[1]) & (nd[, "y"] == min(nd[, "y"])),]
      nd <- rbind(nd1, nd2)
      nd[,"group"] <- 1
      d <- rbind(d, nd)
    }
  }

  d
}

#' Correlation heat plot
#'
#' Draws a correlation matrix as a heat map with ggplot2, each cell labeled
#' with its correlation. By default, variables are put in the order of a
#' hierarchical cluster analysis ([stats::hclust()] of the distances between
#' the rows of the correlation matrix), with dendrograms above and to the
#' right.
#'
#' @export
#' @param d A correlation matrix (any symmetric matrix), or raw data (a data
#'   frame, or a matrix that is not symmetric) to correlate with
#'   [stats::cor()] using pairwise-complete observations
#' @param variable_names Vector of names of variables. By default, the column
#'   names of `d`. `NULL` leaves the names out.
#' @param margins No longer used: ggplot2 makes room for the labels. Kept so
#'   that existing calls still work.
#' @param text_size Size of the cell labels and variable names in points. (It
#'   was in mm in WJSmisc 0.4.0 and earlier; multiply old values by 2.85.)
#' @param dendrograms If TRUE, add dendrograms (only when `reorder_vars` is
#'   TRUE)
#' @param palette_col A vector of colors for the heat map, from low to high
#' @param x_label_angle Angle of the x-axis labels in degrees
#' @param reorder_vars If TRUE, reorder variables based on cluster analysis
#' @param heat_lim Vector of the lower and upper bounds on heat map; values
#'   outside it get the end colors
#' @param heat_pal_values Vector of values from 0 to 1: where on the scale each
#'   color in `palette_col` falls. By default, they are evenly spaced.
#' @param ... Not used. (These were passed to `superheat::superheat()`,
#'   which `cor_heat()` no longer uses; they are ignored with a warning.)
#' @param test_names,heat.lim,heat.pal.values Old names of
#'   `variable_names`, `heat_lim`, and `heat_pal_values`; still work, with a
#'   warning once per session. They must be named in full.
#'
#' @return A ggplot object of the heat map, or, with dendrograms, a
#'   patchwork object with the dendrograms above and to the right of it. Like
#'   any ggplot, it is drawn when printed, and can be changed with `&` (e.g.,
#'   `& ggplot2::theme(...)`).
#' @examples
#' tri2cor(seq(.3,.5, .1), LETTERS[1:3]) |>
#'   cor_heat()
#'
#' cor_heat(mtcars[, c("mpg", "cyl", "disp", "hp", "wt")])
cor_heat <- function(
    d,
    variable_names = colnames(d),
    margins = 0.55,
    text_size = 11.4,
    dendrograms = TRUE,
    palette_col = c("firebrick", "white", "royalblue"),
    x_label_angle = 90,
    reorder_vars = TRUE,
    heat_lim = c(-1, 1),
    heat_pal_values = seq(0,1, 1 / (length(palette_col) - 1)),
    ...,
    test_names,
    heat.lim,
    heat.pal.values) {
  variable_names <- renamed_arg(variable_names, test_names,
                                missing(test_names), "test_names",
                                "variable_names", "cor_heat()")
  heat_lim <- renamed_arg(heat_lim, heat.lim, missing(heat.lim),
                          "heat.lim", "heat_lim", "cor_heat()")
  heat_pal_values <- renamed_arg(heat_pal_values, heat.pal.values,
                                 missing(heat.pal.values), "heat.pal.values",
                                 "heat_pal_values", "cor_heat()")

  check_range(text_size, "text_size", low = 0, strict = TRUE, lengths = 1)
  if (text_size < 7 && !isTRUE(renamed_warned[["cor_heat(text_size)"]])) {
    assign("cor_heat(text_size)", TRUE, envir = renamed_warned)
    warning("In cor_heat(), `text_size` is now in points, not mm, so ",
            text_size, " is very small. For the size it used to be, use ",
            "`text_size = ", round(text_size * ggplot2::.pt, 1), "`. This ",
            "warning appears once per session.", call. = FALSE)
  }
  if (!is.matrix(d) && !is.data.frame(d)) {
    stop("`d` must be a data frame or a matrix.", call. = FALSE)
  }
  is_number <- vapply(as.data.frame(d),
                      function(x) is.numeric(x) || is.logical(x), logical(1))
  if (!all(is_number)) {
    stop("`d` must have only numeric columns. Not numeric: ",
         paste(names(is_number)[!is_number], collapse = ", "), ".",
         call. = FALSE)
  }
  if (!is.null(variable_names) && length(variable_names) != ncol(d)) {
    stop("`variable_names` must have ", ncol(d), " names, one for each ",
         "variable, not ", length(variable_names), ".", call. = FALSE)
  }

  # A symmetric matrix is a correlation matrix; anything else (a data frame,
  # or a matrix that is not symmetric) is raw data to correlate. Symmetry is
  # judged by the values alone, so a matrix with only column names counts.
  if (is.matrix(d) && isSymmetric(unname(d))) {
    r <- d
  } else {
    r <- stats::cor(d, use = "pairwise")
  }

  dots <- list(...)
  if (length(dots) > 0) {
    dot_names <- names(dots)
    if (is.null(dot_names)) dot_names <- rep("", length(dots))
    dot_names[dot_names == ""] <- "(unnamed)"
    warning("cor_heat() no longer uses superheat, so these arguments are ",
            "ignored: ", paste(dot_names, collapse = ", "), ".",
            call. = FALSE)
  }

  dimnames(r) <- list(variable_names, variable_names)
  n <- ncol(r)

  # Order of the variables: by cluster analysis, or as given
  hc <- NULL
  if (reorder_vars && n > 1) {
    distances <- stats::dist(r)
    if (anyNA(distances)) {
      stop("The variables cannot be put in order because some correlations are ",
           "missing. A variable in `d` may have the same value in every row. ",
           "Remove it, or use `reorder_vars = FALSE`.", call. = FALSE)
    }
    hc <- stats::hclust(distances)
  }
  ord <- if (is.null(hc)) seq_len(n) else hc$order
  vars <- variable_names[ord]

  # One row per cell; the first variable is at the bottom left, so the
  # diagonal runs from the bottom left to the top right
  cells <- expand.grid(row = seq_len(n), col = seq_len(n))
  cells$r <- r[cbind(ord[cells$row], ord[cells$col])]
  cells$label <- prob_label(cells$r)

  position_scale <- function(scale_fn, labels) {
    scale_fn(NULL, breaks = seq_len(n), labels = labels,
             limits = c(0.5, n + 0.5), expand = c(0, 0))
  }

  heat <- ggplot(cells, aes(.data$col, .data$row)) +
    geom_tile(aes(fill = .data$r), color = "grey50", linewidth = 0.25) +
    geom_text(aes(label = .data$label), size = text_size / ggplot2::.pt) +
    scale_fill_gradientn(colours = palette_col, values = heat_pal_values,
                         limits = heat_lim, na.value = "white",
                         oob = scales::squish) +
    position_scale(scale_x_continuous, vars) +
    position_scale(scale_y_continuous, vars) +
    theme_minimal(base_size = text_size) +
    theme(legend.position = "none",
          panel.grid = element_blank(),
          axis.text = element_text(size = text_size,
                                   colour = "black"),
          axis.text.x = element_text(angle = x_label_angle,
                                     hjust = if (x_label_angle == 0) 0.5 else 1,
                                     vjust = if (x_label_angle == 0) 1 else 0.5))

  if (!dendrograms || is.null(hc)) return(heat)

  # Dendrograms share the heat map's positions: the top one along x, the
  # right one along y, with the leaves next to the heat map
  segments <- dendrogram_segments(hc)
  top <- ggplot(segments) +
    geom_segment(aes(x = .data$x, y = .data$y,
                     xend = .data$xend, yend = .data$yend)) +
    position_scale(scale_x_continuous, NULL) +
    theme_void()
  right <- ggplot(segments) +
    geom_segment(aes(x = .data$y, y = .data$x,
                     xend = .data$yend, yend = .data$xend)) +
    position_scale(scale_y_continuous, NULL) +
    theme_void()

  top + patchwork::plot_spacer() + heat + right +
    patchwork::plot_layout(ncol = 2, widths = c(4, 1), heights = c(1, 4))
}

#' Format text of a correlation matrix
#'
#' @export
#' @param R a matrix of correlations
#' @param digits Number of decimals to show
#' @param remove_leading_zero If TRUE, remove leading zero from all correlations
#' @param remove_diagonal If TRUE, remove diagonal of ones
#' @param r Old name of `R`; still works, with a warning once per session.
#' @return a matrix of correlations as text, with missing correlations kept as
#'   `NA`
#'
#' @examples
#' tri2cor(.5, LETTERS[1:2]) |>
#'   cor_text()
cor_text <- function(
    R,
    digits = 2,
    remove_leading_zero = TRUE,
    remove_diagonal = FALSE,
    r) {
  R <- renamed_arg(R, r, missing(r), "r", "R", "cor_text()")
  check_square(R, "R")
  # NA alone is logical, which formatC() cannot format as a number
  if (all(is.na(R))) storage.mode(R) <- "double"
  rho <- formatC(R, digits = digits, format = "f")

  if (remove_leading_zero) {
    space_replace <- ifelse(any(R < 0, na.rm = TRUE)," ","")
    rho <- apply(rho, MARGIN = c(1,2), stringr::str_replace, pattern = "^0", replacement = space_replace)
    rho <- apply(rho, MARGIN = c(1,2), stringr::str_replace, pattern = "^-0", replacement = "-")
  }

  if (remove_diagonal) {
    diag(rho) <- ""
  } else {
    diag(rho) <- "1"
  }
  # formatC() writes missing values as "NA"
  is_missing <- is.na(R)
  if (remove_diagonal) diag(is_missing) <- FALSE
  rho[is_missing] <- NA
  rho
}

#' Name for square arrays like correlation matrices
#'
#' @param x a square array, matrix, or data.frame
#' @param value a vector of names
#'
#' @return a named square array, matrix, or data.frame
#' @export
#'
#' @examples
#' R <- tri2cor(.5)
#' R
#' cornames(R) <- c("A", "B")
#' R
`cornames<-` <- function(x, value) {
  # NULL removes the names
  if (!is.null(value) && !identical(dim(x), rep(length(value), 2))) {
    stop("`x` must be a square matrix with one name for each of its columns. ",
         "It has ", NROW(x), " rows and ", NCOL(x), " columns, and there are ",
         length(value), " names.", call. = FALSE)
  }
  dimnames(x) <- list(value, value)
  x
}

#' Regression from correlation matrix
#'
#' @param R correlation matrix
#' @param ind Independent variables: names or column numbers
#' @param dep Dependent variable: a name or column number
#'
#' @return list of coefficients and R2
#' @export
#' @examples
#' R <- matrix(c( 1, .5, .4,
#'               .5,  1, .3,
#'               .4, .3,  1),
#'             nrow = 3,
#'             dimnames = list(c("achievement", "iq", "motivation"),
#'                             c("achievement", "iq", "motivation")))
#' lm_matrix(R, ind = c("iq", "motivation"), dep = "achievement")
lm_matrix <- function(R, ind, dep) {
  check_square(R, "R")
  # Variables are names or column numbers; use numbers from here on, so that
  # they keep their meaning when variables are selected
  position <- function(v, name) {
    i <- if (is.character(v)) match(v, colnames(R)) else match(v, seq_len(ncol(R)))
    if (length(v) == 0 || anyNA(i)) {
      stop("`", name, "` must name variables in `R`",
           if (anyNA(i)) paste0(". Not found: ",
                                paste(v[is.na(i)], collapse = ", ")),
           ".", call. = FALSE)
    }
    i
  }
  ind <- position(ind, "ind")
  dep <- position(dep, "dep")
  if (any(dep %in% ind)) {
    stop("`ind` and `dep` must not have variables in common.", call. = FALSE)
  }
  all_variables <- c(dep, ind)
  Rxx <- R[ind, ind, drop = FALSE]
  iR <- invert(Rxx, "The matrix of the `ind` variables")
  Rxy <- R[ind, dep, drop = FALSE]
  b <- iR %*% Rxy
  R2 <- 1 - det(R[all_variables, all_variables, drop = FALSE]) / det(Rxx)
  sr2 <- (b ^ 2) / diag(iR)
  list(b = b, R2 = R2, sr2 = sr2)
}

#' Create square correlation matrix from lower triangle
#'
#' @param x Vector of correlations: the lower triangle of the matrix, column by
#'   column
#' @param variable_names Vector of variable names. `NULL` leaves the matrix
#'   without names.
#'
#' @return square matrix
#' @export
#'
#' @examples
#' tri2cor(c(.2,.3,.4))
tri2cor <- function(x, variable_names = NULL) {
  # Allow for rounding error in calculated correlations
  check_range(x, "x", -1, 1, allow_na = TRUE, tolerance = 1e-8)
  l <- length(x)
  n <- (1 + sqrt(1 + 8 * l)) / 2
  if (n != round(n)) {
    stop("`x` has ", l, " values, which cannot fill the lower triangle of a ",
         "square matrix. Use 1, 3, 6, 10, 15, ... values.", call. = FALSE)
  }
  R <- matrix(0, n, n)
  R[lower.tri(R)] <- x
  R <- R + t(R)
  diag(R) <- 1
  if (!is.null(variable_names)) {
    if (length(variable_names) != n) {
      stop("`variable_names` must have ", n, " names for this matrix, not ",
           length(variable_names), ".", call. = FALSE)
    }
    cornames(R) <- variable_names
  }
  R
}

# Dendrograms ----

# Segments that draw the dendrogram of an hclust object, with leaves at
# x = 1, ..., n (in the order of hc$order) and y = 0, and each merge at the
# height of its cluster
dendrogram_segments <- function(hc) {
  n <- length(hc$order)
  leaf_x <- match(seq_len(n), hc$order)
  node_x <- numeric(n - 1)
  # x and y of a leaf (negative index) or of an earlier merge (positive)
  position <- function(i) {
    if (i < 0) c(leaf_x[-i], 0) else c(node_x[i], hc$height[i])
  }
  segments <- vector("list", n - 1)
  for (k in seq_len(n - 1)) {
    a <- position(hc$merge[k, 1])
    b <- position(hc$merge[k, 2])
    h <- hc$height[k]
    node_x[k] <- (a[1] + b[1]) / 2
    # Two uprights and the crossbar
    segments[[k]] <- data.frame(x    = c(a[1], b[1], a[1]),
                                y    = c(a[2], b[2], h),
                                xend = c(a[1], b[1], b[1]),
                                yend = c(h, h, h))
  }
  do.call(rbind, segments)
}
