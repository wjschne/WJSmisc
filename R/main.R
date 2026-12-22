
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


#' Converts the default values of a function's arguments to variables and attaches them to the global environment
#'
#' @export
#' @param f Function
#' @return Attaches function arguments to global environment
#' @export
#'
#' @examples
#' my_function <- function(x, y = 2) x + y
#'
#' # Sets y to 2
#' attach_function(my_function)
#' y
#'
#' # Remove y from the global environment
#' rm(y, envir = globalenv())
attach_function <- function(f) {
  # Arguments with a default (those without one have an empty name)
  args <- Filter(function(a) !is.name(a), as.list(formals(f)))
  purrr::walk2(names(args), args, assign, envir = .GlobalEnv)
}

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



#' Create unique combinations of vectors
#'
#' @param ... vectors
#' @param sep Text to put between the values
#'
#' @return A character vector
#' @export
#'
#' @examples
#' cross_vectors(c("a", "b"), c(1,2))
cross_vectors <- function(..., sep = "_") {
  tidyr::expand_grid(...) %>%
    apply(1,
          paste0,
          collapse = sep)
}




#' Create a counter that increments by 1
#'
#' Counts last until the R session ends. They are kept inside WJSmisc, so
#' clearing the workspace does not reset them; use `reset = TRUE`.
#'
#' @param x Name of the counter
#' @param reset Reset the counter to `start`?
#' @param start Starting value
#'
#' @return The counter's new value: `start` the first time and after a reset
#' @export
#'
#' @examples
#' # Default counter is called "main"
#' counter()
#' counter()
#' # Doing this is the same as counter()
#' counter("main")
#' # Reset main counter
#' counter(reset = TRUE)
#' counter()
#' # Reset main counter starting at 10
#' counter(reset = TRUE, start = 10)
#' counter()
#' # Create a different counter
#' counter("other_counter")
#' counter("other_counter")
#' counter("other_counter", reset = TRUE)
#' counter("other_counter")
#' # Default counter unaffected by new counter
#' counter()
counter <- function(x = "main",
                    reset = FALSE,
                    start = 1L) {
  x <- as.character(x)
  if (length(x) != 1 || is.na(x) || !nzchar(x)) {
    stop("`x` must be the name of one counter.", call. = FALSE)
  }
  is_new <- !exists(x, envir = counters, inherits = FALSE)
  value <- if (is_new || reset) start else counters[[x]] + 1L
  assign(x, value, envir = counters)
  value
}

# The current value of each counter(), by name
counters <- new.env(parent = emptyenv())











#' Convert data.frame and tibbles to matrices with named rows and columns
#'
#' @param d data.frame or tibble
#' @param first_col_is_row_names Does the first column have the row names? If
#'   `FALSE`, all columns are kept as data.
#'
#' @return matrix
#' @export
#'
#' @examples
#'
#' d <- data.frame(rname = c("x1", "x2"), x1 = c(1,2), x2 = c(3,4))
#' df2matrix(d)
df2matrix <- function(d, first_col_is_row_names = TRUE) {
  d <- as.data.frame(d)
  if (first_col_is_row_names) {
    rownames(d) <- dplyr::pull(d, 1)
    d <- d[,-1, drop = FALSE]
  }
  as.matrix(d, rownames.force = TRUE)
}


#' Convert a LaTeX math formula to an SVG object
#'
#' Typesets a LaTeX math formula on this computer and converts it to SVG, with
#' every character drawn as an SVG `<path>`, so the result looks the same
#' without any fonts installed.
#'
#' The formula is typeset in display style (`\displaystyle`) with the
#' amsmath and amssymb packages, by `latex` (in a `standalone` document),
#' and converted with `dvisvgm --no-fonts --exact-bbox`. Both programs come
#' with TinyTeX (`tinytex::install_tinytex()`), MiKTeX, and TeX Live, and
#' must be on the PATH. Nothing is sent over the internet.
#'
#' The result is a single `<svg>` element (without an XML declaration) with
#' `xmlns`, `width` and `height` in points (pt), a `viewBox` fitted to the
#' formula, and `fill='currentColor'`, so the formula takes the color of
#' the text around it.
#'
#' Earlier versions sent the formula to a web service (math.vercel.app),
#' which now blocks requests from R.
#'
#' @param eqn The LaTeX math formula, without dollar signs (e.g.,
#'   `"z = \\frac{X - \\mu}{\\sigma}"`).
#' @param preview Should a preview of the formula be shown? By default this is
#'   `TRUE`. The preview needs the htmltools package.
#'
#' @examples
#' # Needs latex and dvisvgm (e.g., from TinyTeX)
#' if (nzchar(Sys.which("latex")) && nzchar(Sys.which("dvisvgm"))) {
#'   # z-score formula
#'   z_score <- eqn2svg(r"(z=\frac{X-\mu}{\sigma})", preview = FALSE)
#'   cat(substr(z_score, 1, 80))
#' }
#' @return A length 1 character vector containing the `<svg>` element.
#'
#' @export
eqn2svg <- function(eqn,
                    preview = TRUE) {
  if (!is.character(eqn) || length(eqn) != 1 || is.na(eqn)) {
    stop("`eqn` must be a single string of LaTeX math.", call. = FALSE)
  }
  if (isTRUE(preview)) check_package("htmltools", "eqn2svg(preview = TRUE)")

  svg <- latex_to_svg(eqn)

  if (isTRUE(preview)) {
    svg %>% htmltools::HTML() %>% htmltools::html_print()
  }

  svg
}

# Typesetting formulas with latex and dvisvgm ----

# The full path of a program on the PATH, or "" if it is not there; a
# function of its own so tests can pretend a program is missing
program_path <- function(program) unname(Sys.which(program))

# Stop with a clear error if a program that `fn` needs is not on the PATH
check_program <- function(program, fn) {
  path <- program_path(program)
  if (!nzchar(path)) {
    stop(fn, " needs the ", program, " program, which was not found. ",
         "It comes with TinyTeX (install with tinytex::install_tinytex()), ",
         "MiKTeX, and TeX Live; make sure it is on the PATH.", call. = FALSE)
  }
  path
}

# Run a program in a folder and return its output lines (with stderr)
run_program <- function(path, args, dir) {
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  # system2() quotes `path` itself, so paths with spaces work
  suppressWarnings(system2(path, args, stdout = TRUE, stderr = TRUE))
}

# SVG text of a LaTeX math formula, typeset with latex and converted with
# dvisvgm in a temporary folder
latex_to_svg <- function(eqn) {
  latex <- check_program("latex", "eqn2svg()")
  dvisvgm <- check_program("dvisvgm", "eqn2svg()")

  dir <- tempfile("eqn2svg")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(c("\\documentclass[border=1pt]{standalone}",
               "\\usepackage{amsmath,amssymb}",
               "\\begin{document}",
               paste0("$\\displaystyle ", eqn, "$"),
               "\\end{document}"),
             file.path(dir, "eqn.tex"), useBytes = TRUE)

  log <- run_program(latex, c("-interaction=nonstopmode", "-halt-on-error",
                              "eqn.tex"), dir)
  if (!file.exists(file.path(dir, "eqn.dvi"))) {
    problem <- grep("^!", log, value = TRUE)
    if (length(problem) == 0) problem <- "see the LaTeX log"
    stop("LaTeX could not typeset `eqn`: ",
         paste(sub("^! *", "", problem), collapse = " "), call. = FALSE)
  }

  log <- run_program(dvisvgm, c("--no-fonts", "--exact-bbox",
                                "--output=eqn.svg", "eqn.dvi"), dir)
  svg_file <- file.path(dir, "eqn.svg")
  if (!file.exists(svg_file)) {
    stop("dvisvgm could not convert the typeset formula: ",
         paste(utils::tail(log, 3), collapse = " "), call. = FALSE)
  }

  svg <- readLines(svg_file, warn = FALSE, encoding = "UTF-8")
  # Drop the XML declaration and comments before the <svg> element
  svg <- svg[seq(grep("<svg", svg, fixed = TRUE)[1], length(svg))]
  svg <- paste(svg, collapse = "\n")
  # Paths without their own fill take the color of the surrounding text
  sub("<svg ", "<svg fill='currentColor' ", svg, fixed = TRUE)
}



#' Test if all the elements of one vector are a subset of another
#'
#' @param part a vector that should be a subset of the whole
#' @param whole a vector
#'
#' @details Needs the testthat package, which WJSmisc suggests but does not
#'   install.
#' @return if successful, an empty vector, if not, an failure message
#' @export
#'
#' @examples
#' if (requireNamespace("testthat", quietly = TRUE)) {
#'   testthat::test_that("is a subset", expect_subset(1:3, 1:10))
#' }
expect_subset <- function(part, whole) {
  check_package("testthat", "expect_subset()")
  # Elements of part that are not in whole, each once, keeping their type
  object <- unique(part[!part %in% whole])
  act <- testthat::quasi_label(rlang::enquo(object), arg = "object")

  act$n <- length(act$val)
  if (act$n == 0) {
    testthat::succeed()
    return(invisible(act$val))
  }

  message <- paste0("The first vector has elements not in the second vector: ", paste0(act$val, collapse = ", "))
  testthat::fail(message)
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


#' Retrieve text within a span or div with a named id
#'
#' @details
#' See [here](https://wjschne.github.io/posts/insert-text-from-one-markdown-document-into-another/) for usage help.
#'
#' @param id the id string (without #).
#' @param file Name of the file
#' @param blockquote Return the text as a block quote?
#'
#' @return a character vector of length 1
#' @export
#' @examples
#' doc <- tempfile(fileext = ".qmd")
#' writeLines(c(
#'   "Scores rose by [half a standard deviation]{#gain}.",
#'   "",
#'   ":::{#summary}",
#'   "The intervention helped most",
#'   "in the first month.",
#'   ":::"
#' ), doc)
#'
#' # Text in a span
#' get_quote("gain", doc, blockquote = FALSE)
#'
#' # Text in a div, as a block quote
#' cat(get_quote("summary", doc))
get_quote <- function(id, file, blockquote = TRUE) {
  blocktext <- ifelse(blockquote, "\n> ", "")

  if (length(id) != 1) {
    stop("`id` must be one id, not ", length(id), ".", call. = FALSE)
  }
  # A connection or URL is left to readLines()
  if (is.character(file) && !any(grepl("^[a-z]+://", file)) &&
      !all(file.exists(file))) {
    stop("`file` was not found: ", paste(file, collapse = ", "), ".",
         call. = FALSE)
  }
  filetext <- readLines(file) |>
    number_crossrefs()

  id_pattern <- stringr::str_escape(id)
  idcount <- sum(stringr::str_count(filetext, paste0("#", id_pattern, "\\b")))
  if (idcount > 1)
    stop("`id` \"", id, "\" appears ", idcount, " times in `file`; ",
         "ids must be unique.", call. = FALSE)

  s <- span_text(paste0(filetext, collapse = "\n"), id_pattern)

  if (is.na(s)) {
    # Lines of the div, joined as a block quote or as plain lines
    s <- filetext |>
      paste0(collapse = "|||") |>
      stringr::str_match(pattern = paste0(":::\\{\\#",
                                          id_pattern,
                                          "\\}(.*?):::"))  |>
      getElement(2) |>
      stringr::str_remove_all("^(\\|\\|\\|)+|(\\|\\|\\|)+$") |>
      stringr::str_replace_all("\\|\\|\\|",
                               ifelse(blockquote, blocktext, "\n"))
    if (!is.na(s)) s <- paste0(blocktext, s)
  } else {
    s <- paste0(blocktext, s)
  }

  if (is.na(s)) {
    stop("Could not find a span ([text]{#", id, "}) or div (:::{#", id,
         "}) in `file`.", call. = FALSE)
  }

  s
}

# Text of the span "[text]{#id}", or NA. Walks back from "]{#id}" to the
# matching "[", so earlier links on the line stay out and nested brackets
# (e.g., citations such as [@smith2020]) stay in. Escaped brackets (\[, \])
# are not counted.
span_text <- function(text, id_pattern) {
  end <- stringr::str_locate(text, paste0("\\]\\{#", id_pattern, "\\}"))[1, "start"]
  if (is.na(end)) return(NA_character_)
  chars <- strsplit(substr(text, 1, end - 1), "")[[1]]
  escaped <- c(FALSE, chars[-length(chars)] == "\\")
  depth <- 0
  for (i in rev(seq_along(chars))) {
    if (escaped[i]) next
    if (chars[i] == "]") depth <- depth + 1
    if (chars[i] == "[") {
      if (depth == 0) return(substr(text, i + 1, end - 1))
      depth <- depth - 1
    }
  }
  NA_character_
}

# Replace Quarto and apaquarto cross-references with numbered labels
# ("@fig-scores" becomes "Figure 1"), numbered in order of first appearance
# within each type
number_crossrefs <- function(x) {
  crossrefs <- c(`@fig-` = "Figure",
                 `@tbl-` = "Table",
                 `@eq-` = "Equation",
                 `@thm-` = "Theorem",
                 `@lem-` = "Lemma",
                 `@cor-` = "Corollary",
                 `@prp-` = "Proposition",
                 `@cnj-` = "Conjecture",
                 `@def-` = "Definition",
                 `@exm-` = "Example",
                 `@exr-` = "Exercise",
                 `apafg-` = "Figure",
                 `apatb-` = "Table")

  replacements <- character()
  for (i in seq_along(crossrefs)) {
    reftype <- names(crossrefs)[i]
    # "@fig-label", where the label ends at the last letter, digit, or _;
    # "{apafg-label}" with its braces
    pattern <- if (startsWith(reftype, "@")) {
      paste0(stringr::str_escape(reftype), "[\\w-]*\\w")
    } else {
      paste0("\\{", stringr::str_escape(reftype), "[^{}]*\\}")
    }
    found <- unique(unlist(stringr::str_extract_all(x, pattern)))
    if (length(found) == 0) next
    replacements <- c(replacements,
                      stats::setNames(paste(crossrefs[[i]], seq_along(found)),
                                      found))
  }

  # Longest first, so "@fig-a" does not replace part of "@fig-ab"
  replacements <- replacements[order(-nchar(names(replacements)))]
  for (i in seq_along(replacements)) {
    x <- stringr::str_replace_all(x, stringr::fixed(names(replacements)[i]),
                                  replacements[[i]])
  }
  x
}

#' Save a ggplot as an SVG file
#'
#' Saves the last plot as a .pdf file with [ggplot2::ggsave()], then converts
#' it to .svg with [pdf2svg()]. Must have the
#' [pdf2svg](https://github.com/dawbarton/pdf2svg) program installed.
#'
#' @param f Filename of the svg file. Omit the ".svg" at the end.
#' @param width Width of the figure in inches
#' @param height Height of the figure in inches
#' @param ... Additional arguments passed to [ggplot2::ggsave()], such as
#'   `units` to give the width and height in other units
#' @return Called for its side effects: writes `f.pdf` and `f.svg` and opens
#'   the svg file. Nothing useful is returned.
#' @export
#' @examples
#' \dontrun{
#' # Needs the pdf2svg program; writes scatter.pdf and scatter.svg
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point()
#' ggsvg("scatter", width = 4, height = 3)
#' }
ggsvg <- function(f, width = 6.5, height = 6.5, ...) {
  ggplot2::ggsave(
    filename = paste0(f, ".pdf"),
    device = grDevices::cairo_pdf,
    width = width,
    height = height,
    ...
  )
  pdf2svg(f)
  file.show(paste0(f, ".svg"))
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

#' Insert latex colors into a matrix
#'
#' @param M matrix of values
#' @param color_cells Matrix of LaTeX colors for the cells (`NA` for none), or
#'   one color for all
#' @param color_rownames Vector of LaTeX colors for the row names (`NA` for
#'   none), or one color for all. `NULL` does not color them.
#' @param color_colnames Vector of LaTeX colors for the column names (`NA` for
#'   none), or one color for all. `NULL` does not color them.
#' @param m Old name of `M`; still works, with a warning once per session.
#'
#' @return matrix
#' @export
#'
#' @examples
#' # A matrix of zeros
#' M <- matrix(0, nrow = 2, ncol = 2)
#'
#' # A matrix of NA values the same size as M
#' latex_colors <- M * NA
#'
#' # Make the top row red
#' latex_colors[1,] <- "red"
#'
#' # Insert colors into M
#' insert_latex_color(M, latex_colors)
insert_latex_color <- function(M,
                               color_cells,
                               color_rownames = NULL,
                               color_colnames = NULL,
                               m) {
  M <- renamed_arg(M, m, missing(m), "m", "M", "insert_latex_color()")
  # Colors for every cell, row, or column, or one color for all
  check_colors <- function(colors, name, n) {
    if (!is.null(colors) && !length(colors) %in% c(1, n)) {
      stop("`", name, "` must have ", n, " colors (`NA` for none) or 1 color ",
           "for all, not ", length(colors), ".", call. = FALSE)
    }
  }
  check_colors(color_cells, "color_cells", length(M))
  check_colors(color_rownames, "color_rownames", NROW(M))
  check_colors(color_colnames, "color_colnames", NCOL(M))

  M[!is.na(color_cells)] <- paste0("\\color{",
                          color_cells[!is.na(color_cells)],
                          "}{",
                          M[!is.na(color_cells)],
                          "}")
  if (is.matrix(M)) {
    if (!is.null(color_colnames) & !is.null(colnames(M))) {
      colnames(M)[!is.na(color_colnames)] <- paste0(
        "\\color{",
        color_colnames[!is.na(color_colnames)],
        "}{",
        colnames(M)[!is.na(color_colnames)],
        "}")
    }

    if (!is.null(color_rownames) & !is.null(rownames(M))) {
      rownames(M)[!is.na(color_rownames)] <- paste0(
        "\\color{",
        color_rownames[!is.na(color_rownames)],
        "}{",
        rownames(M)[!is.na(color_rownames)],
        "}")
    }
  }

  M
}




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


#' Make latex array
#'
#' @param M A matrix or data frame
#' @param left Left delimiter: "(", "[", "|", or "" or `NULL` for none
#' @param right Right delimiter: ")", "]", "|", or "" or `NULL` for none
#' @param env LaTeX environment. `NULL` leaves out the environment and the
#'   delimiters, giving only the rows.
#' @param include_names Include column and row names?
#' @param align Column alignment, such as "r|cc". `NULL` works it out: columns
#'   are centered ("ccc" for three columns), and if there are row names, they
#'   are right-aligned and separated by a vertical line ("r|ccc").
#' @param lines Include lines separating the column and row names?
#' @details `latexarray()` is the old name of `latex_array()`. It still
#'   works, with a warning once per session.
#' @return character string
#' @export
#' @examples
#' M <- diag(3)
#' colnames(M) <- LETTERS[1:3]
#' rownames(M) <- LETTERS[1:3]
#' latex_array(M)
latex_array <- function(M,
                        left = "",
                        right = "",
                        env = "array",
                        include_names = TRUE,
                        align = NULL,
                        lines = TRUE) {
  if (!is.matrix(M) && !is.data.frame(M)) {
    stop("`M` must be a matrix or data frame. For a vector, use t() for a row ",
         "or as.matrix() for a column.", call. = FALSE)
  }
  # NULL is no delimiter, like ""
  if (is.null(left)) left <- ""
  if (is.null(right)) right <- ""
  for (delimiter in list(left, right)) {
    if (length(delimiter) != 1 || is.na(delimiter)) {
      stop("`left` and `right` must each be one delimiter, such as \"(\", or ",
           "\"\" for none.", call. = FALSE)
    }
  }

  if (is.null(align)) newalign <- paste0(rep("c", ncol(M)), collapse = "") else newalign = align

  if (include_names) {
    if (!is.null(colnames(M))) {
      M <- rbind(colnames(M), M)
    }

    if (!is.null(rownames(M))) {
      M <- cbind(rownames(M), M)
      if (lines & is.null(align)) newalign <- paste0("r|", newalign)
    }

    if (!is.null(colnames(M)) & lines) {
      # M[1, 1] <- paste0("\\hline ", M[1, 1])
      M[2, 1] <- paste0("\\hline ", M[2, 1])
    }

  }
  strM <-  paste(apply(
    M,
    MARGIN = 1,
    FUN = paste0,
    collapse = " & "
  ),
  collapse = "\\\\\n")

  # if (include_names & !is.null(colnames(M)) & lines) {
  #   strM <- paste0(strM, "\\\\\n\\hline")
  # }

  if (nchar(left) > 0) {
    left <- paste0("\\left", left)
  }
  if (nchar(right) > 0) {
    right <- paste0("\\right", right)
  }


  if (!is.null(env)) {
    strM <- paste0(
      left,
      "\\begin{",
      env,
      "}{",
      newalign,
      "}\n",
      strM,
      "\n\\end{",
      env ,
      "}",
      right
    )
  }
  strM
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

#' Paste matrix code from clipboard
#'
#' @param digits Number of decimals to round to
#' @param as_matrix Convert to a matrix? If `FALSE`, the code makes a tibble.
#' @return The inserted code, invisibly. Called for its side effect of
#'   inserting the code at the cursor in RStudio.
#' @export
#' @examples
#' \dontrun{
#' # Needs RStudio, the clipr, readr, and rstudioapi packages, and a table
#' # copied to the clipboard (e.g., cells from Excel, with row names in the
#' # first column). Inserts code that rebuilds the table at the cursor. Also
#' # available as an RStudio addin.
#' paste_matrix_from_clipboard(digits = 2)
#' }
paste_matrix_from_clipboard <- function(digits = 2, as_matrix = TRUE) {
  fn <- "paste_matrix_from_clipboard()"
  check_package("clipr", fn)
  check_package("readr", fn)
  check_package("rstudioapi", fn)
  code <- matrix_code(clipr::read_clip(), digits = digits,
                      as_matrix = as_matrix)
  rstudioapi::insertText(code)
  invisible(code)
}

# Code that rebuilds a tab-separated table (the lines of a clipboard copy),
# with numbers rounded to `digits` and, if `as_matrix`, the first column as
# row names of a matrix
matrix_code <- function(lines, digits = 2, as_matrix = TRUE) {
  x <- readr::read_tsv(I(paste0(lines, collapse = "\n")),
                       show_col_types = FALSE)
  rn <- colnames(x)[1]
  # Round the numeric columns
  x[] <- lapply(x, \(v) {
    if (is.numeric(v)) formatC(v, digits = digits, format = "f") else v
  })
  x <- x %>%
    t() %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    apply(1, format) %>%
    apply(1, paste, collapse = "\t") %>%
    paste0(collapse = "\n")

  paste0('readr::read_tsv(I("\n',
         x,
         '"), show_col_types = FALSE)',
         ifelse(as_matrix,
                paste0(" |>\n\ttibble::column_to_rownames(\"",
                       rn,
                       "\") |>\n\tas.matrix()"),
                ""))
}

#' Convert a PDF file to SVG
#'
#' Converts a .pdf file to an .svg file with the same name. Must have the
#' [pdf2svg](https://github.com/dawbarton/pdf2svg) program installed.
#'
#' @export
#' @param f Filename of the pdf file. Omit the ".pdf" at the end.
#' @return Called for its side effect of writing `f.svg`. Invisibly returns
#'   the exit status of the pdf2svg command (`0` means success).
#' @examples
#' \dontrun{
#' # Needs the pdf2svg program; converts figure.pdf to figure.svg
#' pdf2svg("figure")
#' }
pdf2svg <- function(f) {
  if (!nzchar(Sys.which("pdf2svg"))) {
    stop("The pdf2svg program was not found. Install it from ",
         "https://github.com/dawbarton/pdf2svg and make sure it is on the ",
         "PATH.", call. = FALSE)
  }
  status <- system2("pdf2svg", shQuote(paste0(f, c(".pdf", ".svg"))))
  invisible(status)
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

#' Rotate a 2-column matrix
#'
#' @param x A 2-column matrix, or a length-2 vector for one point
#' @param theta Angle in radians, or in degrees if `degrees = TRUE`
#' @param degrees Is `theta` in degrees instead of radians?
#' @param origin Point to rotate around: a length-2 vector, or a 2-column
#'   matrix with a row for each row of `x`
#'
#'
#' @return a rotated 2-column matrix, with the row and column names of `x`
#' @export
#'
#' @examples
#' x <- matrix(seq(10), ncol = 2)
#' rotate2dmatrix(x, pi)
rotate2dmatrix <- function(x, theta, degrees = FALSE, origin = c(0,0)) {

  if (!is.numeric(x)) stop("`x` must be numeric.", call. = FALSE)
  if (!is.numeric(origin)) stop("`origin` must be numeric.", call. = FALSE)

  if (is.matrix(x)) {
    if (ncol(x) != 2) {
      stop("`x` must be a 2-column matrix or a length-2 vector, not a ",
           ncol(x), "-column matrix.", call. = FALSE)
    }
  } else {
    if (length(x) != 2) {
      stop("`x` must be a 2-column matrix or a length-2 vector, not a ",
           "length-", length(x), " vector.", call. = FALSE)
    }
    x <- matrix(x, ncol = 2, nrow = 1)
  }

  if (is.matrix(origin)) {
    if (ncol(origin) != 2) {
      stop("`origin` must be a 2-column matrix or a length-2 vector, not a ",
           ncol(origin), "-column matrix.", call. = FALSE)
    }
    if (nrow(origin) == 1) {
      origin <- matrix(origin, nrow = nrow(x), ncol = 2, byrow = TRUE)
    }
    if (nrow(origin) != nrow(x)) {
      stop("`origin` must have 1 row or as many rows as `x` (", nrow(x),
           "), not ", nrow(origin), ".", call. = FALSE)
    }
  } else {
    if (length(origin) != 2) {
      stop("`origin` must be a 2-column matrix or a length-2 vector, not a ",
           "length-", length(origin), " vector.", call. = FALSE)
    }
    origin <- matrix(origin, nrow = nrow(x), ncol = 2, byrow = TRUE)
  }

  if (degrees) theta <- theta * pi / 180

  # https://www.wikiwand.com/en/Rotation_matrix

  rotated <- ((x - origin) %*%  matrix(c(cos(theta),
                                         -sin(theta),
                                         sin(theta),
                                         cos(theta)),
                                       nrow = 2, ncol = 2)) + origin
  dimnames(rotated) <- dimnames(x)
  rotated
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





#' Convert snake case to subscript
#'
#' @param x Character vector
#' @param sep Separator between the name and its subscript
#' @param prefix Text to put before the subscript
#' @param suffix Text to put after the subscript
#' @param collapse Text with which to join the results into one string, as in
#'   [paste0()]. `NULL` keeps them separate.
#' @param recycle0 Passed to [paste0()]
#'
#' @return a character vector, with missing values kept as `NA`. If `collapse`
#'   is supplied, one string, in which they are written as "NA", as in
#'   [paste0()].
#' @export
#'
#' @examples
#' snake2subscript("x_1")
snake2subscript <- function(x,
                            sep = "_",
                            prefix = "<sub>",
                            suffix = "</sub>",
                            collapse = NULL,
                            recycle0 = FALSE) {
  # Only names that contain `sep` get a subscript; `sep` is plain text
  has_sep <- stringr::str_detect(x, stringr::fixed(sep))
  out <- ifelse(has_sep,
                paste0(stringr::str_replace(x, stringr::fixed(sep), prefix),
                       suffix),
                x)
  out <- paste0(out, collapse = collapse, recycle0 = recycle0)
  if (is.null(collapse)) out[is.na(x)] <- NA
  out
}

#' Wrap sentence strings into lines of roughly equal width
#'
#' @param x a character vector
#' @param max_width the maximum number of characters in a line (unless a word is longer than `max_width`)
#' @param sep character string that separates text lines
#'
#' @return a character vector, with missing values kept as `NA`
#' @export
#'
#' @examples
#' library(ggplot2)
#' d <- data.frame(
#'   Item = c(
#'     "Lorem ipsum dolor sit amet, consectetur adipiscing elit.",
#'     "Duis pretium arcu quis nibh elementum, sed aliquam enim dignissim.",
#'     "Nullam et ornare enim, et egestas odio.",
#'     "Aliquam posuere ante quis magna rutrum, id elementum nulla sodales.",
#'     "Interdum et malesuada fames ac ante ipsum primis in faucibus.",
#'     "Aenean rutrum lorem at metus pretium, malesuada porta tellus facilisis.",
#'     "Vestibulum at convallis enim.",
#'     "Nam malesuada bibendum rutrum.",
#'     "Donec risus sapien, pulvinar vitae porttitor non, lobortis ac felis."
#'   ),
#'   Proportion = seq(.1,.9,.1)
#' )
#' # Keep the items in their original order
#' d$Item <- factor(d$Item, levels = d$Item)
#'
#' # Axis labels with stringr::str_wrap
#' ggplot(d, aes(Proportion, Item)) +
#'   geom_col() +
#'   scale_y_discrete(NULL, labels = \(x) stringr::str_wrap(x, width = 25L))
#'
#' # Axis labels with WJSmisc::str_wrap_equal
#' ggplot(d, aes(Proportion, Item)) +
#'   geom_col() +
#'   scale_y_discrete(NULL, labels = \(x) str_wrap_equal(x, max_width = 25L))
str_wrap_equal <- function(x, max_width = 30L, sep = "\n") {
  check_range(max_width, "max_width", low = 1, lengths = 1)
  purrr::map_chr(x, \(xi) {
    # Find overall text length
    xlen <- stringr::str_length(xi)
    if (is.na(xlen)) {
      NA_character_
    } else {
    # Remove any line breaks
    xi <- stringr::str_replace_all(xi, "\r?\n", " ")
    # Number of lines likely needed (at least 1, even for empty text)
    k <- max(1, ceiling(xlen / max_width))
    # Optimal line length
    preferred_width <- xlen / k
    # Split text into words
    words <- stringr::str_split(xi, pattern = " ", simplify = FALSE)[[1]]
    # Allow lines to break after forward slashes
    parts <- stringr::str_split(words, pattern = "(?<=/)(?=[^/])")
    words <- unlist(parts)
    # Text before each word: nothing if it follows a slash, otherwise a space
    glue <- unlist(lapply(parts, \(p) c(" ", rep("", length(p) - 1))))
    # Number of words in text
    k_words <- length(words)
    # Length of each word in text
    word_len <- stringr::str_length(words)
    # Create empty text lines, enough for each word to start a new one
    textlines <- rep("", k_words + 1)
    # Current text line
    i <- 1
    # Decide whether to add a word to the current line or to start a new line
    for (w in seq(k_words)) {
      # Width of current line before adding a new word
      current_width <- stringr::str_length(textlines[i])
      # Width of current line if a new word is added
      proposed_width <- current_width + word_len[w] + 1
      # Difference between current width and preferred width
      current_difference <- abs(current_width - preferred_width)
      # Difference between proposed width and preferred width
      proposed_difference <- abs(proposed_width - preferred_width)
      # Should we start a new line?
      if (current_difference < proposed_difference | proposed_width > max_width) {
        i <- i + 1
      }
      # Add word to current line and remove extra spaces
      textlines[i] <- stringr::str_trim(paste0(textlines[i], glue[w], words[w]))
    }
    # Collapse non-empty lines by separation character
    paste0(textlines[stringr::str_length(textlines) > 0], collapse = sep)
  }})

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


#' Compute the angle of a vector
#'
#' @param x A length-2 vector: the point whose angle is wanted
#' @param origin A length-2 vector: the point from which the angle is measured
#' @param degrees Return the angle in degrees instead of radians?
#' @param allow_negative Return an angle between -pi and pi (-180 and 180
#'   degrees)? If `FALSE`, it is between 0 and 2 * pi (0 and 360 degrees).
#'
#' @return A length-1 vector
#' @export
#'
#' @examples
#' vector_angle(c(1,1))
#' vector_angle(c(1,1), degrees = TRUE)
vector_angle <- function(x, origin = c(0, 0), degrees = FALSE, allow_negative = FALSE) {
  if (length(x) != 2) {
    stop("`x` must be a length-2 vector, not length ", length(x), ".",
         call. = FALSE)
  }
  if (length(origin) != 2) {
    stop("`origin` must be a length-2 vector, not length ", length(origin),
         ".", call. = FALSE)
  }
  x_0 <- x - origin
  theta <- atan2(x_0[2], x_0[1])
  if (theta < 0 & !allow_negative) theta <- 2 * pi + theta
  if (degrees) theta <- theta * 180 / pi

  theta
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

