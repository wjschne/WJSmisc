# Changelog

## WJSmisc 0.5.0.9000

- [`skewed_axis()`](https://wjschne.github.io/WJSmisc/reference/skewed_axis.md)
  draws `axis_title` just past the positive end of the axis. Before, it
  was ignored. The default is now `NULL`, for no title, so plots that do
  not set it look the same.
- [`skewed_axis()`](https://wjschne.github.io/WJSmisc/reference/skewed_axis.md)
  is black by default. Before, its default `color` was `NA`, which drew
  nothing visible.

## WJSmisc 0.5.0

### Breaking changes

- [`cor_heat()`](https://wjschne.github.io/WJSmisc/reference/cor_heat.md)’s
  `text_size` is in points, as in the other functions, not mm. The
  default plot looks the same, but **calls that set `text_size` need a
  new value**: multiply the old one by 2.85 (e.g., 4 is now 11.4).
  Values below 7 give a warning once per session.
- [`counter()`](https://wjschne.github.io/WJSmisc/reference/counter.md)
  keeps its counts inside WJSmisc instead of creating `WJSmisc_counter`
  in the global environment. Clearing the workspace no longer resets the
  counts (use `reset = TRUE`), and they are not saved with it.

### Bug fixes

- [`lm_matrix()`](https://wjschne.github.io/WJSmisc/reference/lm_matrix.md)
  gives the right results when variables are given by column number.
  **Check results from calls like `lm_matrix(R, 1:2, 3)`**: the numbers
  were applied to a reordered matrix, so predictors and outcomes could
  be mixed up. Calls with variable names, or with the outcomes in the
  first columns, were right.

### Improvements

- More functions check their input and say what to fix, instead of
  giving an unclear error or a wrong result. For example, these gave
  results without an error and now stop:
  - [`cor_text()`](https://wjschne.github.io/WJSmisc/reference/cor_text.md)
    with a matrix that is not square, whose “diagonal” was replaced with
    ones;
  - [`tri2cor()`](https://wjschne.github.io/WJSmisc/reference/tri2cor.md)
    with values that are not from -1 to 1;
  - [`lm_matrix()`](https://wjschne.github.io/WJSmisc/reference/lm_matrix.md)
    with a variable that is both a predictor and an outcome;
  - [`cor_ellipse()`](https://wjschne.github.io/WJSmisc/reference/cor_ellipse.md),
    [`pthreshold()`](https://wjschne.github.io/WJSmisc/reference/pthreshold.md),
    [`rbeta_ms()`](https://wjschne.github.io/WJSmisc/reference/rbeta_ms.md),
    and [`x2z()`](https://wjschne.github.io/WJSmisc/reference/x2z.md)
    with a negative `sigma`;
  - [`cor_ellipse()`](https://wjschne.github.io/WJSmisc/reference/cor_ellipse.md)
    and
    [`multivariate_ci()`](https://wjschne.github.io/WJSmisc/reference/multivariate_ci.md)
    with `ci = 95` rather than `.95`;
  - [`insert_latex_color()`](https://wjschne.github.io/WJSmisc/reference/insert_latex_color.md)
    with the wrong number of colors;
  - [`plot_norm()`](https://wjschne.github.io/WJSmisc/reference/plot_norm.md)
    with more than one `x`.
- [`latex_array()`](https://wjschne.github.io/WJSmisc/reference/latex_array.md)
  accepts `NULL` for `left` and `right`, for no delimiter.
- Help pages give the units of arguments and say what `NULL` does, and
  [`plot_moderation()`](https://wjschne.github.io/WJSmisc/reference/plot_moderation.md)’s
  describes `criterion_label` correctly.

## WJSmisc 0.4.0

### Breaking changes

- [`p_value_apa()`](https://wjschne.github.io/WJSmisc/reference/p_value_apa.md)
  (and its old name,
  [`pvalueAPA()`](https://wjschne.github.io/WJSmisc/reference/p_value_apa.md))
  no longer hides which side of .05 a p-value is on: a value that would
  round to .05, or across it, gets three decimals. For example, .049 was
  `".05"` and is now `".049"`; .052 was `".05"` and is now `".052"`.
  Only p-values from about .045 to .055 change. A new `alpha` argument
  sets the level (default .05); `alpha = NULL` gives the old rounding.
  It also now takes a vector of p-values (`NA` gives `NA`), so it works
  on a column, and gives an error for values that are not numbers from 0
  to 1.

- WJSmisc depends on fewer packages (16 instead of 25). rlist, vctrs,
  corrr, and tidyselect are no longer used. These are now suggested
  rather than installed with WJSmisc, and the functions that need them
  say so with a clear error if they are missing:

  - forcats, for
    [`plot_loading()`](https://wjschne.github.io/WJSmisc/reference/plot_loading.md);
  - shiny, for
    [`irt_plot_app()`](https://wjschne.github.io/WJSmisc/reference/irt_plot_app.md);
  - readr and rstudioapi, for
    [`paste_matrix_from_clipboard()`](https://wjschne.github.io/WJSmisc/reference/paste_matrix_from_clipboard.md);
  - htmltools, for
    [`eqn2svg()`](https://wjschne.github.io/WJSmisc/reference/eqn2svg.md)’s
    preview;
  - GPArotation, which WJSmisc itself never used, but which
    [`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html) needs for
    oblique rotations such as its default, oblimin.

- [`cor_heat()`](https://wjschne.github.io/WJSmisc/reference/cor_heat.md)
  draws with ggplot2 and patchwork instead of superheat, which is no
  longer a dependency. The plot looks much the same (same order of
  variables, colors, cell labels, and dendrograms), but:

  - it returns a ggplot object (or, with dendrograms, a patchwork
    object) instead of drawing the plot and invisibly returning
    superheat’s list. At the console or in R Markdown it is drawn as
    before; inside a function or loop, call
    [`print()`](https://rdrr.io/r/base/print.html). It can now be
    changed with ggplot2, e.g., `cor_heat(d) & ggplot2::theme(...)`;
  - `margins` is no longer used (ggplot2 makes room for the labels), and
    other superheat arguments passed through `...` are ignored with a
    warning.

- Error messages in
  [`cor_ellipse()`](https://wjschne.github.io/WJSmisc/reference/cor_ellipse.md),
  [`get_quote()`](https://wjschne.github.io/WJSmisc/reference/get_quote.md),
  [`rbeta_ms()`](https://wjschne.github.io/WJSmisc/reference/rbeta_ms.md),
  [`rotate2dmatrix()`](https://wjschne.github.io/WJSmisc/reference/rotate2dmatrix.md),
  [`tri2cor()`](https://wjschne.github.io/WJSmisc/reference/tri2cor.md),
  and
  [`vector_angle()`](https://wjschne.github.io/WJSmisc/reference/vector_angle.md)
  are reworded: they name the argument, say what was wrong, and no
  longer show the call. Code that matches the old message text needs
  updating.

- [`paste_matrix_from_clipboard()`](https://wjschne.github.io/WJSmisc/reference/paste_matrix_from_clipboard.md)
  reads the clipboard with the clipr package (now needed, instead of the
  Windows-only
  [`utils::readClipboard()`](https://rdrr.io/r/utils/clipboard.html)),
  returns the inserted code invisibly, and writes code that uses
  `readr::read_tsv(I(...))` and the native pipe.

### New functions

- [`availability()`](https://wjschne.github.io/WJSmisc/reference/availability.md)
  lists open times from one or more iCalendar (`.ics`) calendars, ready
  to paste into an email. It handles recurring events, skipped and
  rescheduled occurrences, time zones, daylight saving time, buffers
  around meetings, and protected times.
  [`availability_check()`](https://wjschne.github.io/WJSmisc/reference/availability_check.md)
  summarizes what a calendar contains, without meeting details, for
  troubleshooting. Defaults can be set once with options named
  `WJSmisc.availability.*`, e.g.,
  `options(WJSmisc.availability.days = 5)`. (Development versions before
  2026-12-22 used `availability.*`, which is no longer read.)
- [`str_wrap_equal()`](https://wjschne.github.io/WJSmisc/reference/str_wrap_equal.md)
  wraps text into lines of about equal length.

### Improvements

- Functions and arguments are renamed so that the same idea has the same
  name everywhere. The old names still work, with a warning once per
  session, and `?old_name` opens the new help page.

  | Old | New |
  |----|----|
  | [`pvalueAPA()`](https://wjschne.github.io/WJSmisc/reference/p_value_apa.md) | [`p_value_apa()`](https://wjschne.github.io/WJSmisc/reference/p_value_apa.md) |
  | [`latexarray()`](https://wjschne.github.io/WJSmisc/reference/latex_array.md) | [`latex_array()`](https://wjschne.github.io/WJSmisc/reference/latex_array.md) |
  | [`modregplot()`](https://wjschne.github.io/WJSmisc/reference/plot_moderation.md) | [`plot_moderation()`](https://wjschne.github.io/WJSmisc/reference/plot_moderation.md) |
  | [`plotnorm()`](https://wjschne.github.io/WJSmisc/reference/plot_norm.md) | [`plot_norm()`](https://wjschne.github.io/WJSmisc/reference/plot_norm.md) |
  | `angle2vjust(as_degrees)`, `angle2hjust(as_degrees)` | `degrees` |
  | `cor_ellipse(mean, sd, p)` | `mu`, `sigma`, `ci` |
  | `cor_text(r)` | `R` |
  | `cor_heat(test_names, heat.lim, heat.pal.values)` | `variable_names`, `heat_lim`, `heat_pal_values` |
  | `insert_latex_color(m)` | `M` |
  | `latexarray(includenames)` | `latex_array(include_names)` |
  | `multivariate_ci(v_names)` | `variable_names` |
  | `plot_loading(font_size)` | `text_size` |
  | `pvalueAPA(mindigits, maxdigits)` | `p_value_apa(digits, max_digits)` |
  | `skewed_axis(family)` | `font_family` |

  Renamed arguments keep their position, so calls that do not name them
  are unchanged. A call that uses an old argument name but gives later
  arguments by position, such as `cor_text(r = R, 3)`, may stop with an
  error asking for the new name.

- ggarrow, which WJSmisc never used, is no longer a suggested package,
  so installing WJSmisc with its suggested packages no longer needs a
  package from GitHub.

- WJSmisc now states that it needs R 4.1.0 or later. It already did,
  because it uses the native pipe (`|>`).

### Bug fixes

- [`plot_loading()`](https://wjschne.github.io/WJSmisc/reference/plot_loading.md)
  puts each loading under its own factor. By default, it sorted the
  factor names but not the factors, so when psych reorders the factors
  (e.g., MR2, MR1, MR3, which can vary from run to run), loadings and
  factor correlations were shown under the wrong names. **Check figures
  made with the default names.** The factors are now in psych’s order.
  Names given in `factor_names` are used as before: in the order of the
  columns of `f$loadings`. The wrong number of names now gives a clear
  error.

- [`plot_loading()`](https://wjschne.github.io/WJSmisc/reference/plot_loading.md)
  works for orthogonal rotations (e.g., varimax), showing only the
  loadings. It used to stop with an error.

- Missing values stay `NA` in
  [`cor_text()`](https://wjschne.github.io/WJSmisc/reference/cor_text.md),
  [`prob_label()`](https://wjschne.github.io/WJSmisc/reference/prob_label.md),
  [`proportion_round()`](https://wjschne.github.io/WJSmisc/reference/proportion_round.md),
  [`proportion2percentile()`](https://wjschne.github.io/WJSmisc/reference/proportion2percentile.md),
  [`remove_leading_zero()`](https://wjschne.github.io/WJSmisc/reference/remove_leading_zero.md),
  [`signs_centered()`](https://wjschne.github.io/WJSmisc/reference/signs_centered.md),
  and
  [`snake2subscript()`](https://wjschne.github.io/WJSmisc/reference/snake2subscript.md).
  Depending on the function, they became text such as “NA%” or stopped
  with an error.

- [`prob_label()`](https://wjschne.github.io/WJSmisc/reference/prob_label.md)
  with `digits` works for negative values.

- [`rotate2dmatrix()`](https://wjschne.github.io/WJSmisc/reference/rotate2dmatrix.md)
  keeps the column names of `x`.

- [`str_wrap_equal()`](https://wjschne.github.io/WJSmisc/reference/str_wrap_equal.md)
  handles every line break and slash in the text, not only the first of
  each, and keeps the spaces around a slash (e.g., “and / or”). Empty
  text is returned as it is instead of causing an error.

- [`proportion2percentile()`](https://wjschne.github.io/WJSmisc/reference/proportion2percentile.md)
  writes very small values in full (“.00001”) instead of in scientific
  notation (“1e-05”).

- [`parallel_analysis()`](https://wjschne.github.io/WJSmisc/reference/parallel_analysis.md)
  no longer gives a tidyselect deprecation warning.

- [`parallel_analysis()`](https://wjschne.github.io/WJSmisc/reference/parallel_analysis.md)
  labels the marked point “Last suggested factor”. It said “Last
  observed eigenvalue above simulated data”, which was often not true of
  the line shown (the mean of the simulated eigenvalues; psych uses
  their 95th percentile). With `factor_based = FALSE`, the title, axis,
  and label now say “components” instead of “factors”.

- [`cor_heat()`](https://wjschne.github.io/WJSmisc/reference/cor_heat.md)
  correlates a matrix of raw data (one that is not symmetric) instead of
  stopping with “object ‘r’ not found”, and uses a correlation matrix
  with only column names as given.

- [`expect_subset()`](https://wjschne.github.io/WJSmisc/reference/expect_subset.md)
  gives a clear error when testthat is not installed.

- [`cor_ellipse()`](https://wjschne.github.io/WJSmisc/reference/cor_ellipse.md)
  split by `split_y` alone (without `split_x`) no longer fails with
  “undefined columns selected”, and places its split by the mean of x
  rather than the mean of y.

- [`availability()`](https://wjschne.github.io/WJSmisc/reference/availability.md)
  gives a clear error when no days are left to report (e.g., a
  `start_date` in the past), instead of failing inside
  [`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html).

- [`cor_ellipse()`](https://wjschne.github.io/WJSmisc/reference/cor_ellipse.md)
  with a single `sd` value (e.g., `sd = 2`) no longer fails; the value
  was copied into `mean` instead of `sd`.

- [`eqn2svg()`](https://wjschne.github.io/WJSmisc/reference/eqn2svg.md)
  works again. The web service it used (math.vercel.app) began blocking
  requests from R in December 2026, so
  [`eqn2svg()`](https://wjschne.github.io/WJSmisc/reference/eqn2svg.md)
  now typesets the formula on your computer with `latex` and `dvisvgm`,
  which come with TinyTeX, MiKTeX, and TeX Live, and needs no internet
  connection. The result is still one `<svg>` element with every
  character drawn as a path, now in display style with amsmath and
  amssymb, sized in points, and `fill='currentColor'`. LaTeX errors in
  `eqn` are reported, and a missing `latex` or `dvisvgm` gives a clear
  error.

- [`get_quote()`](https://wjschne.github.io/WJSmisc/reference/get_quote.md):

  - works on files without cross-references (it used to fail);
  - numbers cross-references with the right labels (`@thm-` gave
    “Lemma”, `@lem-` gave “Corollary”, and so on; `@tbl-` and `apatb-`
    now give “Table”);
  - handles references followed by punctuation, such as
    `(see `[`@fig-gain`](https://github.com/fig-gain)`);`, which used to
    cause a regular-expression error;
  - finds a span by its own brackets, so an earlier link on the same
    line no longer leaks into the result, and spans with citations or
    line breaks work;
  - no longer ends div text with `>`, and without `blockquote` joins div
    lines with line breaks instead of running them together.

- [`pdf2svg()`](https://wjschne.github.io/WJSmisc/reference/pdf2svg.md)
  works outside Windows (it used `shell()`), handles file names with
  spaces, and gives a clear error when the pdf2svg program is missing.

- [`plot_loading()`](https://wjschne.github.io/WJSmisc/reference/plot_loading.md)
  no longer gives tidyselect deprecation warnings.

- `pvalueAPA(1)` gives `"1.00"` instead of `"1.."`, and
  `pvalueAPA(p, maxdigits = 4)` for very small `p` gives `"<.0001"`
  instead of `"<1e-04"`.

- [`rbeta_ms()`](https://wjschne.github.io/WJSmisc/reference/rbeta_ms.md)’s
  error for a `sigma` that is too large states the right limit,
  `sqrt(mu * (1 - mu))`.

- [`snake2subscript()`](https://wjschne.github.io/WJSmisc/reference/snake2subscript.md)
  leaves names without the separator alone (`"y"` gave `"y</sub>"`) and
  treats `sep` as plain text (`sep = "."` matched any character).

- [`rotate2dmatrix()`](https://wjschne.github.io/WJSmisc/reference/rotate2dmatrix.md)
  with an `origin` matrix of one row per point no longer rearranges the
  origins.

### Documentation

- Every help page for a WJSmisc function has examples and a description
  of its return value. Examples that need outside programs, files, the
  internet, or RStudio are not run.
- [`availability()`](https://wjschne.github.io/WJSmisc/reference/availability.md)’s
  help page has its own title and lists each argument once.
- [`signs_centered()`](https://wjschne.github.io/WJSmisc/reference/signs_centered.md)’s
  help page says which graphics devices can draw its labels;
  `pdf(encoding = "ISOLatin1")`, which `R CMD check` uses, cannot.
- The examples no longer give deprecation warnings with current ggplot2
  and readr (e.g.,
  [`angle2vjust()`](https://wjschne.github.io/WJSmisc/reference/angle2vjust.md)’s
  example uses `border.colour` instead of `label.size`).
