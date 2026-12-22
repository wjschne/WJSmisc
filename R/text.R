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

# Reading Quarto files ----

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
