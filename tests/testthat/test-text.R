test_that("str_wrap_equal",{
  expect_equal(str_wrap_equal("Split this sentence in half.", max_width = 20), "Split this\nsentence in half.")
})

test_that("get_quote finds spans and divs in files without cross-references", {
  doc <- withr::local_tempfile(fileext = ".qmd", lines = c(
    "Scores rose by [half a standard deviation]{#gain}.",
    "",
    ":::{#summary}",
    "The intervention helped.",
    ":::"
  ))
  expect_equal(get_quote("gain", doc, blockquote = FALSE),
               "half a standard deviation")
  expect_equal(get_quote("gain", doc), "\n> half a standard deviation")
  expect_match(get_quote("summary", doc), "> The intervention helped.",
               fixed = TRUE)
  expect_error(get_quote("missing", doc), "Could not find")
})

test_that("get_quote numbers each kind of cross-reference", {
  refs <- c(fig = "Figure", tbl = "Table", eq = "Equation", thm = "Theorem",
            lem = "Lemma", cor = "Corollary", prp = "Proposition",
            cnj = "Conjecture", def = "Definition", exm = "Example",
            exr = "Exercise")
  for (i in seq_along(refs)) {
    doc <- withr::local_tempfile(fileext = ".qmd", lines = paste0(
      "[See @", names(refs)[i], "-a and @", names(refs)[i], "-b.]{#q}"))
    expect_equal(get_quote("q", doc, blockquote = FALSE),
                 paste0("See ", refs[[i]], " 1 and ", refs[[i]], " 2."))
  }
  doc <- withr::local_tempfile(fileext = ".qmd",
    lines = "[As in {apafg-scores} and {apatb-means}.]{#q}")
  expect_equal(get_quote("q", doc, blockquote = FALSE),
               "As in Figure 1 and Table 1.")
})

test_that("get_quote handles punctuation and overlapping labels", {
  doc <- withr::local_tempfile(fileext = ".qmd", lines = c(
    "[Scores rose (see @fig-gain); losses fell (@fig-gain-loss).]{#q}",
    "[Also @fig-gain: @fig-gain-loss? Yes, @tbl-means]{#r}"))
  expect_equal(get_quote("q", doc, blockquote = FALSE),
               "Scores rose (see Figure 1); losses fell (Figure 2).")
  expect_equal(get_quote("r", doc, blockquote = FALSE),
               "Also Figure 1: Figure 2? Yes, Table 1")
})

test_that("get_quote joins div lines without a trailing marker", {
  doc <- withr::local_tempfile(fileext = ".qmd", lines = c(
    ":::{#summary}", "First line.", "Second line.", ":::"))
  expect_equal(get_quote("summary", doc),
               "\n> First line.\n> Second line.")
  expect_equal(get_quote("summary", doc, blockquote = FALSE),
               "First line.\nSecond line.")
})

test_that("get_quote takes only the span's own brackets", {
  doc <- withr::local_tempfile(fileext = ".qmd", lines = c(
    "See [the site](https://x.org) and [this result]{#link}.",
    "[Effects were large [@smith2020; @lee2021].]{#cite}",
    "[Outer [inner [deep]] text]{#nested}",
    r"([A \[literal\] bracket]{#escaped})",
    "[]{#empty}",
    "[A span that",
    "continues]{#multiline}"))
  expect_equal(get_quote("link", doc, blockquote = FALSE), "this result")
  expect_equal(get_quote("cite", doc, blockquote = FALSE),
               "Effects were large [@smith2020; @lee2021].")
  expect_equal(get_quote("nested", doc, blockquote = FALSE),
               "Outer [inner [deep]] text")
  expect_equal(get_quote("escaped", doc, blockquote = FALSE),
               r"(A \[literal\] bracket)")
  expect_equal(get_quote("empty", doc, blockquote = FALSE), "")
  expect_equal(get_quote("multiline", doc, blockquote = FALSE),
               "A span that\ncontinues")
})

test_that("snake2subscript subscripts only names with the separator", {
  expect_equal(snake2subscript(c("x_1", "y", "beta_12")),
               c("x<sub>1</sub>", "y", "beta<sub>12</sub>"))
  # Only the first separator starts the subscript
  expect_equal(snake2subscript("x_1_2"), "x<sub>1_2</sub>")
  # sep is plain text, not a regular expression
  expect_equal(snake2subscript("x.1", sep = "."), "x<sub>1</sub>")
  expect_equal(snake2subscript(c("a_1", "b_2"), collapse = ", "),
               "a<sub>1</sub>, b<sub>2</sub>")
})

test_that("str_wrap_equal keeps empty text", {
  expect_equal(str_wrap_equal(c("", "a b")), c("", "a b"))
})

test_that("str_wrap_equal handles every line break and slash", {
  expect_equal(str_wrap_equal("a\nb\nc\r\nd"), "a b c d")
  expect_equal(str_wrap_equal("aa/bb/cc/dd"), "aa/bb/cc/dd")
  # Lines can break after any slash
  expect_equal(str_wrap_equal("aaaa/bbbb/cccc", max_width = 6),
               "aaaa/\nbbbb/\ncccc")
  # Spaces around a slash are kept, and double slashes are not split
  expect_equal(str_wrap_equal("and / or"), "and / or")
  expect_equal(str_wrap_equal("https://a", max_width = 4), "https://\na")
  # Many long words, each on its own line
  words <- rep("abcdefghij", 40)
  expect_equal(str_wrap_equal(paste(words, collapse = " "), max_width = 100,
                              sep = " "), paste(words, collapse = " "))
  expect_equal(str_wrap_equal(paste(rep("abcdefghij", 40), collapse = "/"),
                              max_width = 3, sep = ""),
               paste(rep("abcdefghij", 40), collapse = "/"))
})
