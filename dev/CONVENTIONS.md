# WJSmisc Conventions

The rules WJSmisc follows, so that new functions look and behave like the
existing ones. Each rule has an ID (e.g., ARG-3) that commits, NEWS
entries, and reviews can refer to.

WJSmisc is a grab bag (formatting numbers, correlation matrices, plotting
helpers, LaTeX and SVG output, calendar availability), so these rules are
about the parts every function shares: names, arguments, conditions,
documentation, and tests. Where the code is mixed, the rule follows the
newest code (`R/availability.R`, 2026) and the older departures are listed
under [Open inconsistencies](#open-inconsistencies).

**Keeping this document current**

* A change that sets or changes a convention updates this file in the same
  commit.
* Rules marked *Checkable* are checked by `tests/testthat/test-conventions.R`
  (NAME-1, ARG-3 for `T` and `F` only, ARG-5, DOC-1, DOC-6). A failure
  names the function, argument, or line to fix. Prefer adding a check there
  over adding prose.
* Before each release, review this file against the code (see
  `dev/priorities.md`).
* Known departures from a rule are listed under [Open
  inconsistencies](#open-inconsistencies) until they are fixed or accepted
  as exceptions.

## New-function checklist

- [ ] Name follows [NAME](#function-names)
- [ ] Arguments follow [ARG](#arguments): first argument, shared names, defaults
- [ ] Bad input gives an error that names the argument and says how to fix it ([COND](#errors-warnings-and-messages))
- [ ] Packages used only here are in Suggests and checked before use ([DEP](#dependencies))
- [ ] Help page: title, description, every argument, `@return`, examples that run ([DOC](#documentation))
- [ ] Placed in the right file and under a heading ([CODE-3](#code), [CODE-4](#code))
- [ ] Tests ([TEST](#tests))
- [ ] Listed under its family in `_pkgdown.yml` (building the site stops if a page is missing) and in NEWS ([NEWS](#news))

---

## Function names

**NAME-1: Names are snake_case verbs or nouns** (`cor_heat()`,
`make_indicators()`, `str_wrap_equal()`). *Checkable.*

**NAME-2: Converters are named `from2to`** (`cor2pcor()`, `df2matrix()`,
`tri2cor()`, `x2z()`, `proportion2percentile()`, `snake2subscript()`).
Use this form for any function whose job is to turn one representation into
another.

**NAME-3: Families share a prefix.** `cor_*` for correlation matrices,
`plot_*` and `gg*` for graphics, `str_*` for string helpers (as in
stringr), `availability*` for the calendar tools. Random-number generators
follow base R: `r<distribution>_<parameterization>` (`rbeta_ms()`).

**NAME-4: Replacement functions use the `name<-` form** (`` `cornames<-` ``)
and return the modified object.

**NAME-5: Renaming a function keeps the old name working.** The old name
stays in `R/renamed.R` as a wrapper with its original arguments that calls
the new function after `warn_renamed()`, which warns once per session. It
is documented on the new function's help page (`@rdname`), so `?old_name`
still works, and the change is recorded in NEWS. No removal is scheduled;
removing an old name is a decision recorded in `dev/priorities.md`.
(Decided 2026-12-08: `pvalueAPA()` → `p_value_apa()`, `latexarray()` →
`latex_array()`, `modregplot()` → `plot_moderation()`, `plotnorm()` →
`plot_norm()`.)

## Arguments

**ARG-1: The first argument names what the function takes.**

| Input | Name |
|---|---|
| A vector (numbers, strings) | `x` |
| An angle | `theta` |
| A probability or proportion | `p` |
| A data frame of raw data | `d` |
| A correlation matrix | `R` (a single correlation: `r`) |
| A matrix to format (LaTeX) | `M` |
| A file name | `f` |
| A fitted factor analysis | `f` |
| A calendar | `calendar` |

*Why:* the name tells users what to pipe in.

**ARG-2: The same idea has the same name, and the same default, everywhere.**

| Idea | Name | Default |
|---|---|---|
| Decimals shown | `digits` | `2` |
| Most decimals shown before a value is rounded off or shown as a bound (e.g., `"<.001"`) | `max_digits` | varies |
| Rounding unit passed to scales (e.g., `.01`) | `accuracy` | `.01` |
| Drop the leading zero of values that cannot exceed 1 | `remove_leading_zero` | `TRUE` |
| Mean and *SD* of a normal distribution | `mu`, `sigma` | `0`, `1` |
| Reliability coefficient | `rxx` | none |
| Confidence level | `ci` | `.95` |
| Significance level | `alpha` | `.05` |
| Angles in degrees rather than radians | `degrees` | `FALSE` |
| Origin of a 2D rotation or angle | `origin` | `c(0, 0)` |
| Font family | `font_family` | `"sans"` (`NA` in `skewed_axis()`, which adds to a plot and uses its theme's font) |
| Text size in points | `text_size` | varies with the plot |
| Variable names for a matrix | `variable_names` | `NULL` (the matrix's own names) |
| Show row and column names | `include_names` | `TRUE` |
| Names of factors in a factor analysis (factors, not variables) | `factor_names` | the factors' own names |
| Separator | `sep` | `"_"` for names, `"\n"` for lines |
| Copy the result to the clipboard | `copy` | `interactive()` |
| Time zone | `tz` | `Sys.timezone()` |

**ARG-3: Logical arguments are questions with `TRUE`/`FALSE` defaults**,
named for what happens when `TRUE` (`show_proportion`, `reorder_vars`,
`remove_diagonal`, `weekends`). Write `TRUE` and `FALSE`, never `T` and `F`.
*Checkable.*

**ARG-4: `NULL` means "work it out" or "leave it out".** A `NULL` default
either computes the value from other arguments or omits that element of
the output (e.g., `tz_label = NULL` drops the time-zone note). Say which in
the help page.

**ARG-5: Arguments are snake_case.** Arguments passed through to ggplot2
keep ggplot2's own names (e.g., `label.padding` in `geom_richlabel()`).
*Checkable.*

**ARG-6: Defaults a user would set once come from options.** The option is
named `WJSmisc.<function>.<argument>` and read with
`getOption("WJSmisc.<function>.<argument>", <default>)` in the signature, as
in `availability()`. The package name keeps it from clashing with another
package's options (decided 2026-12-22). `availability_check()` shares
`availability()`'s options. List every such option in the help page's Details. A
secret or machine-specific value (a calendar link) may also come from an
environment variable, never from a file in the package.

**ARG-7: Renaming an argument keeps the old name working.** The new name
takes the old one's position, so positional calls keep working. The old
name goes at the end of the arguments (after `...` if there is one, where
it must be named in full), without a default, and is read with
`renamed_arg(new, old, missing(old), "old", "new", "fn()")`, which uses
the old value when it is given and warns once per session. If the new name
also has a value, it stops: arguments given by position may have moved up
by one (`cor_text(r = R, 3)`). Document the
old name as "Old name of `new`" and record the change in NEWS. No removal
is scheduled (as for NAME-5). (Decided 2026-12-08, replacing "for one
release".)

## Return values

**RET-1: Formatters return a character vector the same length as their
input** (`prob_label()`, `remove_leading_zero()`, `signs_centered()`,
`str_wrap_equal()`), with `NA` kept as `NA`.

**RET-2: Plotting functions return a ggplot (or patchwork) object** and do
not print it, so users can add layers and themes.

**RET-3: Functions run for their output return it invisibly.** A function
whose main job is to print or copy text (`availability()`,
`availability_check()`) prints it with `cat()` and returns the text, or a
list of what it printed, invisibly.

**RET-4: Matrix helpers keep row and column names.** A function that takes
a named matrix returns one with the same names (`cor2pcor()`, `tri2cor()`
with `variable_names`).

## Errors, warnings, and messages

**COND-1: Conditions use base R with `call. = FALSE`**
(`stop(..., call. = FALSE)`, `warning(..., call. = FALSE)`), as in
`R/availability.R`. (cli is not a dependency; adopting it is an open
decision in `dev/priorities.md`.)

**COND-2: A message names the argument in backticks, says what was
wrong, and says how to fix it**, in full sentences ending with a period:
"Supply `calendar` (an .ics file or URL), set
options(WJSmisc.availability.calendar = ...), or set the AVAILABILITY_CALENDAR
environment variable."

**COND-3: Check the input most likely to be wrong, at the top of exported
functions.** Check an argument when a plausible mistake would give a wrong
result without an error (a negative `sigma`, `ci = 95`), or an error that does
not say what to fix. Skip the check when R's own error is already clear. Use
the helpers in `R/utils-checks.R` (`check_number()`, `check_range()`,
`check_square()`, `invert()`). Internal helpers may assume valid input.
(Narrowed 2026-12-22 from "check input".)

**COND-4: Warn instead of stopping when partial output is still useful**
(e.g., one unreadable event in a calendar), and warn once per problem, not
once per occurrence.

**COND-5: `message()` is for side effects the user should know about**
("Copied to clipboard."), not for progress chatter.

## Privacy

**PRIV-1: Diagnostic output never shows private content.** Functions that
read personal data (calendars) report only counts, dates, and time-zone
names in their summaries and errors, never titles, people, locations, or
descriptions, so the output can be pasted into an issue or a chat.

**PRIV-2: Secret links are shortened before they are printed** (with
`mask_link()`, or `mask_text()` for a message from R), in output and in
error messages.

**PRIV-3: Test fixtures are synthetic.** Example calendars and data in
`inst/extdata` and `tests/` contain no real names, addresses, or links.

## Documentation

**DOC-1: Every exported function has a title, a description, every
argument documented, `@return`, and `@examples`.** *Checkable* (from the
Rd files).

**DOC-2: An argument's documentation gives its accepted values, units
(points for text sizes, inches for figure sizes, minutes for durations),
and what `NULL` does.** A logical argument is described as a question
("Include Saturday and Sunday?").

**DOC-3: Examples run without side effects.** They do not write files,
open apps, or touch the clipboard (pass `copy = FALSE`); functions that
must do so wrap their examples in `\dontrun{}` and say why. Examples use
data shipped with the package or with base R (`system.file("extdata", ...)`).

**DOC-4: Examples call other packages with `pkg::fun()`**, not
`library()`, except for ggplot2, whose `+` syntax needs it attached.

**DOC-5: Shared arguments are documented once** and inherited with
`@inheritParams`.

**DOC-6: Non-ASCII characters are written as `\u` escapes in R code**
(e.g., `" "`, `"−"`); roxygen comments may contain UTF-8.
*Checkable.*

**DOC-7: The README is short and shows a selection of functions**, each with
a picture or output. It does not need to cover every family; longer
treatments go in the vignettes. It is built from `README.Rmd`; edit the
`.Rmd`, never `README.md`. (Decided 2026-12-22, replacing "for each
family".)

## Tests

**TEST-1: Each exported function has a test**, in `tests/testthat/test-<file>.R`
matching its file in `R/`.

**TEST-2: Test descriptions say what behavior is checked**
("availability applies buffers, protected times, and DST"), not just the
function's name.

**TEST-3: Tests that depend on the clock, the time zone, or the platform
fix them.** Pass `start_date` and `tz` explicitly; skip platform-specific
tests with `skip_on_os()`. Code that reads the clock calls an internal
helper (`current_time()`), which tests replace with
`local_mocked_bindings()`. Examples, which cannot mock, use dates relative
to today (`Sys.Date() + 1`).

**TEST-4: Suggested packages are skipped when missing**
(`skip_if_not_installed()`).

**TEST-5: Plot functions are tested by their structure** (layers, labels,
data), not only by not erroring.

## Code

**CODE-1:** tidyverse style; roxygen2 with markdown.

**CODE-2: Other packages are called with `pkg::fun()`.** Only ggplot2 and
patchwork are imported whole, and only `%>%` and the tidy-eval helpers are
re-exported.

**CODE-3: Files.** A family large enough to have its own internal helpers
gets its own file (e.g., `R/availability.R`). Everything else goes in
`R/main.R`, in alphabetical order by function name.

**CODE-4: A file with more than one part is organized under descriptive
headings** written as RStudio sections (`# ---- Heading ----` or
`# Heading ----`), so they appear in the document outline. A heading names
what its functions do (`# ---- ICS parsing ----`), not the kind of function
(not `# Helpers ----`). Exported functions come first, then the helpers
they use.

**CODE-5: Internal helpers are not exported** and have a one-line comment
above them saying what they do, instead of a roxygen block.

## Dependencies

**DEP-1: Imports holds only packages used unconditionally by exported
functions.** A package used by one function, or only for an optional
feature (clipr for `copy`), goes in Suggests and is checked before use:
with `check_package("pkg", "fn()")` (in `R/utils-packages.R`) where the
function cannot work without it, which gives a clear error and can be
tested by replacing `has_package()`; or with `requireNamespace()` and a
quiet fallback where the package is optional (clipr in `availability()`).
Prefer base R to a package used for one small step (as for rlist, vctrs,
corrr, and tidyselect, removed 2026-12-08). Examples of functions that
need a suggested package are guarded with `requireNamespace()`.
Exception: signs stays in Imports although only `signs_centered()` uses
it, because that function is a thin wrapper whose `...` goes to
`signs::signs()`.

**DEP-2: No dependencies outside CRAN** for anything in Imports. A package
from GitHub (`Remotes:`) may be in Suggests only for vignettes, and the
vignette must still build without it.

**DEP-3: System programs** (pdf2svg, LaTeX) are found with `Sys.which()`
and give a clear error if missing. Use `system2()`, not the Windows-only
`shell()`; it quotes the program's path itself, so do not wrap it in
`shQuote()` (that quotes it twice on Windows). `eqn2svg()` finds programs
with `check_program()`, which tests can make fail by replacing
`program_path()`, and runs them in a temporary folder that it deletes.
Examples that need a program run only when `Sys.which()` finds it, and
tests that need one skip when it is missing. (`pdf2svg()` still checks
inline, with its own message; it can move to `check_program()` once that
message is not specific to TeX.)

## NEWS

**NEWS-1:** Every user-visible change has an entry in `NEWS.md` under the
development version, grouped under "Breaking changes", "New functions",
"Improvements", and "Bug fixes", in that order.

**NEWS-2:** An entry says what changed, what happened before, and how to
get the old behavior if it changed.

---

## Open inconsistencies

Each needs a decision: fix it, or record it as an exception to the rule.
Found while drafting this document (2026-12-06).

Resolved on 2026-12-06: 1 (the stray roxygen block above `availability()`
was deleted; the help page now has its own title, description, and
details, and each argument once) and 20 (the availability tests fix the
clock through an internal `current_time()`, recorded under TEST-3;
`availability()` gives a clear error when no days are left; its examples
use `Sys.Date() + 1`), and 21 (`eqn2svg()`'s example is in `\dontrun{}`,
the equation is URL-encoded, a failed or blocked request gives a clear
error, and tests replace the internal `fetch_lines()` instead of going
online).

Resolved on 2026-12-07: 2 (examples for `get_quote()` and `lm_matrix()`
that run; `\dontrun{}` for `ggsvg()`, `pdf2svg()`, and
`paste_matrix_from_clipboard()`, which need outside programs, files, or
RStudio; `if (interactive())` for `irt_plot_app()`). Writing the
`get_quote()` example showed that it failed on any file without
cross-references; that is fixed, and the other `get_quote()` problems are
row 22.

Resolved on 2026-12-07: 22 (`get_quote()` numbers cross-references with an
internal `number_crossrefs()`: labels realigned, `@tbl-` and `apatb-` give
"Table", references are matched by label characters and replaced as fixed
text, longest first; div lines no longer end with `> `, and without
`blockquote` they are joined by line breaks instead of run together; the
id is escaped; each reference type is tested) and 23 (`get_quote()` finds
a span with an internal `span_text()`, which walks back from `]{#id}` to
the matching `[`: earlier links stay out, nested and citation brackets stay
in, escaped brackets are not counted, and spans may cross lines).

Resolved on 2026-12-07: 3 (`@return` for `cor_ellipse()`, `cor_heat()`,
`ggsvg()`, `irt_plot_app()`, `parallel_analysis()`,
`paste_matrix_from_clipboard()`, `pdf2svg()`, `plot_loading()`,
`plotnorm()`, and `x2z()`, checked against what each returns; every help
page except the re-exports `pipe` and `tidyeval` now has a Value section)
and 24 (`ggsvg()` and `pdf2svg()` have short titles, with the rest in the
description; `tools::checkRd()` now flags only `signs_centered`, for
non-ASCII text, which it reports only when a page is checked outside the
package's declared UTF-8 encoding).

Resolved on 2026-12-07, the rows that needed no decision:

* 11: `T`/`F` replaced with `TRUE`/`FALSE`.
* 12: every `stop()` in `R/main.R` uses `call. = FALSE` and names the
  argument (COND-1/2). Rewriting them found two bugs, now fixed and tested:
  `cor_ellipse()` copied a single `sd` into `mean`, and `rotate2dmatrix()`
  tested `nrow(origin == 1)`, which rearranged an origin of one row per
  point. `rbeta_ms()`'s message also stated the wrong limit for `sigma`.
* 13: examples use `pkg::fun()`; only ggplot2 is attached (DOC-4).
  `expect_subset()`'s example is guarded with `requireNamespace()`.
* 16: `pdf2svg()` checks `Sys.which("pdf2svg")`, calls `system2()` with
  quoted file names, and returns the exit status invisibly (not tested with
  the program, which is not installed on the development machine).
* 17: `paste_matrix_from_clipboard()` returns its code invisibly, reads the
  clipboard with clipr (Suggests) instead of the Windows-only
  `readClipboard()`, and builds the code in an internal, tested
  `matrix_code()`.
* 18: tests for `cor2pcor()`, `cornames<-`, `cor_text()`, `df2matrix()`,
  `tri2cor()`, `cor_ellipse()`, `multivariate_ci()`, `pvalueAPA()`,
  `proportion_round()`, `proportion2percentile()`, `pthreshold()`,
  `cross_vectors()`, `counter()`, `latexarray()`, `insert_latex_color()`,
  `make_indicators()`, `ggtext_size()`, `attach_function()`, and the plot
  functions `plotnorm()`, `modregplot()`, `geom_richlabel()`, and
  `plot_loading()` (whose tidyselect deprecation warnings were fixed).
  Since tested: `cor_heat()` (2026-12-08) and `parallel_analysis()`
  (2026-12-22). Still untested: `irt_plot_app()` and `ggsvg()`, which need
  an app or outside program.
  `pvalueAPA()` gave `"1.."` for `p = 1`, and `snake2subscript()` added a
  stray `</sub>` to names without the separator and treated `sep` as a
  regular expression (both fixed). The test named "snake2subscript" tested
  `vector_angle()`; it is renamed, and `snake2subscript()` has its own.
* 19: `NEWS.md` created; the version is now 0.3.0.9000, because R's NEWS
  parser does not read a "(development version)" heading.

Resolved on 2026-12-07: 26 (`R CMD check` draws examples on
`pdf(encoding = "ISOLatin1")`, which has no minus sign or figure space;
`signs_centered()`'s example now prints the labels and draws its plots only
when `interactive()`, the help page says which devices can draw the labels,
and a test draws them on `cairo_pdf()`. `R CMD check` without vignettes
passes with 0 errors, 0 warnings, and 0 notes).

Resolved on 2026-12-08: 4–10, by renaming and keeping the old names working
(NAME-5 and ARG-7 now say how):

* 4: `pvalueAPA()` → `p_value_apa()`, `latexarray()` → `latex_array()`,
  `modregplot()` → `plot_moderation()`, `plotnorm()` → `plot_norm()`.
* 5: `as_degrees` → `degrees` in `angle2vjust()` and `angle2hjust()`.
* 6: `mindigits`/`maxdigits` → `digits`/`max_digits` in `p_value_apa()`
  (`pvalueAPA()` keeps the old names); `prob_label()` keeps `accuracy`,
  which it passes to scales.
* 7: `mean`, `sd`, `p` → `mu`, `sigma`, `ci` in `cor_ellipse()`. Its
  split-by-y-only branch, which always failed, is fixed (it read a missing
  `group` column and compared x with the mean of y).
* 8: `family` → `font_family` in `skewed_axis()` (default `NA`, recorded
  under ARG-2); `font_size` → `text_size` in `plot_loading()`.
* 9: `test_names` (`cor_heat()`) and `v_names` (`multivariate_ci()`) →
  `variable_names`; `includenames` → `include_names` in `latex_array()`.
  `factor_names` (`plot_loading()`) is kept, because it names factors, not
  variables (recorded under ARG-2).
* 10: `heat.lim`, `heat.pal.values` → `heat_lim`, `heat_pal_values` in
  `cor_heat()`.

Resolved on 2026-12-08: 27 (`expect_subset()` checks for testthat with an
internal `check_package()` in `R/utils-packages.R`, which
`paste_matrix_from_clipboard()` now uses for clipr too; tests replace
`has_package()` to check the error) and 28 (`cor_heat()` uses a symmetric
matrix as a correlation matrix, judging symmetry by its values alone, and
correlates anything else, including a matrix that is not symmetric).

Resolved on 2026-12-08, in part: 15 (superheat). `cor_heat()` draws with
ggplot2 and patchwork instead of `superheat::superheat()`, and superheat is
no longer a dependency. The variables are in the same order as before
(`stats::hclust()` of `stats::dist()` of the correlation matrix, which is
what superheat's `pretty.order` used), with dendrograms above and to the
right. `margins` is kept but no longer used; other arguments in `...` are
ignored with a warning; it returns a ggplot (or patchwork) object instead of
superheat's list (RET-2). The ggarrow part was resolved on 2026-12-22 (below).

Resolved on 2026-12-08: 14. Imports went from 25 packages to 16:

* Replaced with base R: rlist (`attach_function()`), vctrs
  (`expect_subset()`), corrr (`plot_loading()`'s factor correlations), and
  tidyselect (`paste_matrix_from_clipboard()`; not in the original list,
  but used only there). Output checked to be the same as before.
* Moved to Suggests and checked with `check_package()`: forcats
  (`plot_loading()`), shiny (`irt_plot_app()`), readr and rstudioapi
  (`paste_matrix_from_clipboard()`), and htmltools (`eqn2svg()`'s
  preview only).
* GPArotation moved to Suggests: WJSmisc never used it (a placeholder line
  in `plot_loading()` referred to it), but `psych::fa()` needs it for
  oblique rotations, so the help page and example say so.
* signs is kept in Imports as an exception (recorded under DEP-1).

Resolved on 2026-12-13: 25. `p_value_apa()` takes vectors (`NA` gives
`NA`; an empty vector gives `character()`), checks that `p` is numeric and
from 0 to 1, and gains `alpha = .05`: a value that would round to `alpha`
with `digits` decimals, or to its other side, gets `max_digits` decimals
(.049 → `".049"`, .052 → `".052"`). Compared with the old function on every
p from 0 to 1 in steps of .0001 (and several `digits`, `max_digits`, and
`inline` settings), only values from .0451 to .0549 changed. `alpha = NULL`
gives the old rounding. Recorded under ARG-2.

Resolved on 2026-12-22: the rest of 15 (ggarrow). No code, test, or vignette
used ggarrow, although the row said that the vignettes did, so it is removed
from Suggests and the `Remotes` field is gone. `R CMD check` with vignettes,
with only declared packages visible (`_R_CHECK_SUGGESTS_ONLY_=true`), passes
with 0 errors, 0 warnings, and 0 notes.

Resolved on 2026-12-22: 29 (the short README showed nothing for some
families), by changing DOC-7 to ask for a selection.

Resolved on 2026-12-22: 30 (`mask_link()` keeps only the site and a few
common file names, such as `calendar.ics`, and is used in every error about a
calendar, including the reason R gives) and 31 (`availability()` checks its
settings and `availability_check()` checks `days`, with `check_number()` and
`check_time_range()`). Also 32 (the time-zone note names the zone on the dates
listed), 33 (the formatters keep `NA`, tested together in `test-main.R`),
35 (`rotate2dmatrix()` keeps the names of `x`), and 36 (`m` → `M` in
`insert_latex_color()`, `r` → `R` in `cor_text()`; `theta` for angles added
to ARG-1).

Resolved after 0.4.0, on 2026-12-22: 34, by narrowing COND-3 to the mistakes
that matter and adding checks for them. Testing likely mistakes also found that
`lm_matrix()` misread column numbers.

Rows 37-42 were found in the review before 0.4.0 (2026-12-22), by
reading the code and running the cases named. Add new rows below them, from 43:

| # | Rule | Departure | Suggested resolution |
|---|---|---|---|
| 37 | ARG-2 | `cor_heat()`'s `text_size` is in mm, not points; `make_indicators()`'s `digits` is 3; `variable_names` defaults to the input's names rather than `NULL` in `cor_heat()` and `multivariate_ci()` | Change `cor_heat()` to points; record the others as exceptions |
| 38 | DOC-2, ARG-4 | Several help pages omit units (`ggsvg()` inches, `skewed_axis()` and `plot_loading()` points) or what `NULL` does (`split_x`, `split_y`, `color_rownames`, `env`), and logical arguments are described as "If TRUE, ..." rather than as questions. `plot_moderation()` describes `criterion_label` as the moderator's label | Fix the units, `NULL`, and the wrong description; accept "If TRUE, ..." |
| 39 | DOC-3 | The examples of `attach_function()` and `counter()` leave objects in the global environment; `counter()` itself keeps `WJSmisc_counter` there | Keep the counters in an internal environment (like `renamed_warned`); record `attach_function()` as an exception |
| 40 | DOC-5 | Shared arguments (`digits`, `font_family`, `text_size`, `degrees`, `remove_leading_zero`) are documented separately, in different words | Limit the rule to functions in the same family |
| 41 | TEST-1, TEST-4 | `ggsvg()` has no test, and `irt_plot_app()` only a test of its missing package. Tests of `R/renamed.R` and `R/utils-packages.R` are in `test-main.R`. Most tests that use withr do not skip when it is missing | Add withr skips; record the two functions as exceptions; move the tests when `R/main.R` is split |
| 42 | CODE-3, CODE-4, CODE-5 | `R/main.R` is not in alphabetical order, and everything after `eqn2svg()`'s helpers falls under their heading. `R/availability.R` starts with helpers, and 13 of its helpers have no comment | Add the comments now; settle the rest with the decision on splitting `R/main.R` |
