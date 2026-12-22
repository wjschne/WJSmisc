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
