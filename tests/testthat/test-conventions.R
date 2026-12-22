# Checks of the rules marked *Checkable* in dev/CONVENTIONS.md. Each check
# lists what departs from the rule, so a failure names what to fix.

# ---- What the package contains ----

ns <- asNamespace("WJSmisc")

# Functions defined in WJSmisc, exported or not (leaves out re-exports)
own_functions <- function(names) {
  fns <- mget(names, envir = ns, inherits = TRUE)
  Filter(function(f) is.function(f) && identical(environment(f), ns), fns)
}
all_functions <- own_functions(ls(ns, all.names = TRUE))
exported <- own_functions(getNamespaceExports("WJSmisc"))

# Every call to the function `name` in an expression
calls_to <- function(expr, name) {
  if (!is.call(expr)) return(list())
  found <- if (identical(expr[[1]], as.name(name))) list(expr)
  # Empty arguments, as in x[1, ], cannot be passed on
  parts <- Filter(is.call, as.list(expr))
  c(found, unlist(lapply(parts, calls_to, name = name), recursive = FALSE))
}

# Old names of functions (NAME-5) and of arguments (ARG-7)
is_old_name <- function(f) length(calls_to(body(f), "warn_renamed")) > 0
old_arguments <- function(f) {
  vapply(calls_to(body(f), "renamed_arg"),
         function(x) as.character(x[[4 + 1]]), character(1))
}
current <- Filter(Negate(is_old_name), exported)

is_snake_case <- function(x) grepl("^[a-z][a-z0-9]*(_[a-z0-9]+)*$", x)

# ---- Names and arguments ----

test_that("the checks find the package's functions and old names", {
  expect_true(all(c("cor_heat", "availability", "cornames<-") %in%
                    names(current)))
  expect_true("pvalueAPA" %in% setdiff(names(exported), names(current)))
  expect_false("as_label" %in% names(exported))
  expect_true("heat.lim" %in% old_arguments(cor_heat))
})

test_that("exported functions have snake_case names (NAME-1)", {
  # Replacement functions end in <- (NAME-4)
  names <- sub("<-$", "", names(current))
  expect_equal(names[!is_snake_case(names)], character())
})

test_that("arguments have snake_case names (ARG-5)", {
  # Matrices are R and M (ARG-1); the names of ggplot2 and ggtext arguments
  # and aesthetics are kept, in either spelling of color
  passed_on <- c(names(formals(ggplot2::geom_label)),
                 names(formals(ggtext::geom_richtext)),
                 names(ggtext::GeomRichText$default_aes))
  allowed <- c("...", "R", "M", passed_on,
               sub("colour", "color", passed_on, fixed = TRUE))
  departures <- lapply(names(current), function(name) {
    args <- setdiff(names(formals(current[[name]])),
                    c(allowed, old_arguments(current[[name]])))
    args <- args[!is_snake_case(args)]
    if (length(args)) paste0(name, "(", args, ")")
  })
  expect_equal(as.character(unlist(departures)), character())
})

test_that("code uses TRUE and FALSE, not T and F (ARG-3)", {
  uses_t_or_f <- vapply(all_functions, function(f) {
    any(c("T", "F") %in% all.names(as.call(c(as.name("{"), as.list(f)))))
  }, logical(1))
  expect_equal(names(all_functions)[uses_t_or_f], character())
})

# ---- Help pages ----

# The help pages, from the source when it is there (devtools::test()) and
# from the installed package when it is not (R CMD check)
help_pages <- function() {
  source <- test_path("..", "..")
  if (dir.exists(file.path(source, "man"))) {
    tools::Rd_db(dir = source)
  } else {
    tools::Rd_db("WJSmisc", lib.loc = dirname(system.file(package = "WJSmisc")))
  }
}

rd_tags <- function(rd) {
  vapply(rd, function(x) c(attr(x, "Rd_tag"), "")[1], character(1))
}

# The parts of a help page with one tag (e.g., "\\alias")
rd_parts <- function(rd, tag) rd[rd_tags(rd) == tag]

rd_text <- function(x) trimws(paste(unlist(x), collapse = ""))

# An argument name, with \dots (which has no text of its own) written out
rd_dots <- function(x) {
  lapply(x, function(part) {
    if (identical(attr(part, "Rd_tag"), "\\dots")) "..." else part
  })
}

test_that("exported functions are fully documented (DOC-1)", {
  pages <- help_pages()
  aliases <- lapply(pages, function(rd) {
    vapply(rd_parts(rd, "\\alias"), rd_text, character(1))
  })
  departures <- lapply(names(exported), function(name) {
    page <- pages[vapply(aliases, function(a) name %in% a, logical(1))]
    if (length(page) != 1) return(paste0(name, ": no help page"))
    rd <- page[[1]]

    sections <- c("\\title", "\\description", "\\value", "\\examples")
    empty <- vapply(sections, function(tag) {
      !nzchar(rd_text(rd_parts(rd, tag)))
    }, logical(1))

    # Each \item's first part names one or more arguments: "x, y"
    items <- rd_parts(unlist(rd_parts(rd, "\\arguments"), recursive = FALSE),
                      "\\item")
    documented <- lapply(items, function(item) {
      if (!nzchar(rd_text(item[[2]]))) return(NULL)
      strsplit(rd_text(rd_dots(item[[1]])), ",\\s*")[[1]]
    })
    undocumented <- setdiff(names(formals(exported[[name]])),
                            unlist(documented))

    missing <- c(sub("\\", "", sections[empty], fixed = TRUE),
                 if (length(undocumented)) paste0("`", undocumented, "`"))
    if (length(missing)) paste0(name, ": ", missing)
  })
  expect_equal(as.character(unlist(departures)), character())
})

# ---- Source files ----

test_that("non-ASCII characters are escaped in code (DOC-6)", {
  files <- list.files(test_path("..", "..", "R"), "[.]R$", full.names = TRUE)
  # R CMD check has no source files here, but checks this rule itself
  skip_if(length(files) == 0, "The source files are not available")
  departures <- lapply(files, function(file) {
    code <- parse(file, keep.source = TRUE, encoding = "UTF-8")
    tokens <- utils::getParseData(code, includeText = TRUE)
    tokens <- tokens[tokens$terminal & tokens$token != "COMMENT", ]
    lines <- unique(tokens$line1[grepl("[^ -~\\s]", tokens$text, perl = TRUE)])
    if (length(lines)) paste0(basename(file), ":", lines)
  })
  expect_equal(as.character(unlist(departures)), character())
})
