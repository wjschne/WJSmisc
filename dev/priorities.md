# WJSmisc Development Priorities

Working checklist for WJSmisc development. Check items off (`- [x]`) as they are finished, and add new items under the right section. Keep finished items in place until the next release, then move them to the **Done** section (and to NEWS.md).

Last reviewed: 2026-12-22

## Decisions needed

- [ ] **CRAN or GitHub only?** WJSmisc is installed from GitHub (version 0.3). CRAN would require the Imports cleanup and documentation items below (CONVENTIONS open inconsistencies 2, 3, 14–16) (all done by 2026-12-22, as is the new `Description`). Staying on GitHub makes those good practice rather than blockers. Decide before ordering the rest of this list.
- [ ] **cli for conditions?** COND-1 records base `stop()`/`warning()` with `call. = FALSE`, because cli is not a dependency. apa7 uses cli; switching would make messages consistent across the two packages at the cost of one Import (rlang, already imported, would also do).
- [x] **Rename or keep old names?** Decided 2026-12-08: rename, and keep the old names working with a warning once per session (NAME-5, ARG-7; CONVENTIONS rows 4–10). No removal is scheduled.
- [ ] **Remove the old names someday?** `pvalueAPA()`, `latexarray()`, `modregplot()`, `plotnorm()` (in `R/renamed.R`) and the old argument names. Nothing forces this; decide only if the warnings or the wrappers become a burden.
- [x] **Which README is right?** Decided 2026-12-22: the short one, `README.Rmd`. The sections it dropped (number formatting, correlations, parallel analysis, and loadings) are covered by the vignettes. `README.md` is rebuilt from it, and its code no longer gives warnings. To rebuild: install WJSmisc, then `rmarkdown::render("README.Rmd")` and delete `README.html`.
- [x] **New backend for `eqn2svg()`?** Done 2026-12-13: it typesets locally with `latex` and `dvisvgm --no-fonts` (both on the development machine: TinyTeX's latex, MiKTeX's dvisvgm), with tests that skip when either is missing. Background: as of 2026-12-06, math.vercel.app answers scripted requests with a Vercel Security Checkpoint (a JavaScript browser challenge, HTTP 429), so `eqn2svg()` cannot get an SVG from R; it now says so in a clear error. Options: render locally with LaTeX and `dvisvgm` (both come with TinyTeX; no network, but needs a TeX installation), use MathJax through Node (`mathjax-full`, a system dependency), or deprecate `eqn2svg()`. Do not try to get past the challenge.
- [ ] **Split `R/main.R`?** It holds about 50 functions (about 2,200 lines). Candidate files by family: `R/correlations.R` (`cor_*`, `cor2pcor()`, `tri2cor()`, `lm_matrix()`, `cornames<-`), `R/formatting.R` (`prob_label()`, `p_value_apa()`, `remove_leading_zero()`, `signs_centered()`, `proportion*()`, `str_wrap_equal()`, `snake2subscript()`), `R/plots.R`, `R/latex-svg.R`, `R/geometry.R` (angles and rotation). One file per commit that changes nothing else, listed in `.git-blame-ignore-revs`. If done, update CODE-3.

## Before the next release

- [x] **Fix `plot_loading()`'s factor names.** By default it puts the sorted names on the columns in their original order, so when psych reorders the factors (common), loadings and factor correlations appear under the wrong names: for `psych::fa(psych::bfi[, 1:25], 5)`, N1 loads .81 on MR2 but is plotted under MR1. In every version since 2019 (found and fixed 2026-12-22)
- [x] Fix `plot_loading()` for orthogonal rotations (e.g., varimax), which have no factor correlations: it stops with "only matrix diagonals can be replaced" (found and fixed 2026-12-22)
- [x] Change "WJSmisc 0.3.0.9000" in `warn_renamed()`'s message to the release number (done 2026-12-22)
- [ ] Review `dev/CONVENTIONS.md` against the code and decide or fix its open inconsistencies (every release). Reviewed 2026-12-22 for 0.4.0: only row 42 is open, which waits for the decision on splitting `R/main.R`
- [ ] `skewed_axis()`'s `axis_title` does nothing: draw the title or retire the argument (found 2026-12-22)
- [x] Fix `str_wrap_equal()` for text with more than one line break or slash: only the first of each is handled (found and fixed 2026-12-22)
- [x] `proportion2percentile()` writes very small values in scientific notation: `1e-7` gives "1e-05" (found and fixed 2026-12-22)
- [x] Merge `feature/availability` into the default branch (done in pull request #2; the fixes below were pushed directly. The default branch was renamed from `master` to `main` on 2026-12-08)
- [x] Fix the duplicated roxygen block above `availability()` (CONVENTIONS open inconsistency 1) and re-document (done 2026-12-06)
- [x] Fix the availability tests that fail once their fixed dates pass, and the unclear error when no dates are left (CONVENTIONS open inconsistency 20; done 2026-12-06)
- [x] Make `eqn2svg()`'s example safe offline (CONVENTIONS open inconsistency 21; done 2026-12-06). All 47 example files now run.
- [x] Create `NEWS.md` (inconsistency 19), with `availability()` and `availability_check()` as the first entries (done 2026-12-07; development version 0.3.0.9000)
- [x] Bump `Version` to the release number (0.4.0 and 0.5.0 done 2026-12-22) (`Date` removed 2026-12-22)
- [x] Add `Config/testthat/edition: 3` to DESCRIPTION (done 2026-12-22; testthat >= 3.2.0, for `local_mocked_bindings()`)
- [x] Run `devtools::check()` with 0 errors, 0 warnings, and 0 notes (`dev/` is in `.Rbuildignore`). On 2026-12-07, without vignettes: 0 errors, 0 warnings, 0 notes. On 2026-12-22, `R CMD check` with vignettes: 0 errors, 0 warnings, 0 notes. Run again just before release Run again on 0.4.0 and 0.5.0 (2026-12-22): 0 errors, 0 warnings, 0 notes.
- [x] Fix `signs_centered()`'s example so `R CMD check` passes (inconsistency 26; done 2026-12-07)
- [x] Rebuild the pkgdown site. Since 2026-12-22, GitHub builds it from every push to `main` (`.github/workflows/pkgdown.yaml`) and publishes it from the `gh-pages` branch. `docs/` is no longer tracked. The workflow deletes `CLAUDE.md` first, because pkgdown would make a public page from it; keep that step if `usethis::use_pkgdown_github_pages()` is run again (it also replaces `_pkgdown.yml`).
- [x] Fix `cor_heat()` for matrices that are not symmetric (inconsistency 28; done 2026-12-08)

## Documentation

- [x] Examples for `get_quote()`, `ggsvg()`, `irt_plot_app()`, `lm_matrix()`, `paste_matrix_from_clipboard()`, `pdf2svg()` (inconsistency 2; done 2026-12-07)
- [x] Fix `get_quote()`'s cross-reference labels and regex escaping (inconsistency 22; done 2026-12-07)
- [x] Fix `get_quote()`'s greedy span matching (inconsistency 23; done 2026-12-07)
- [x] Clear the deprecation warnings that examples give (2026-12-07; done 2026-12-13: all examples now run without warnings): ~~`label.size` in `geom_richlabel()` (ggplot2 3.5.0: use `linewidth`)~~ (it was in `angle2vjust()`'s example, `geom_label(label.size = NA)`, now `border.colour = NA`, which draws the same plot pixel for pixel; `geom_richlabel()` gave no warning), ~~`size` for lines from superheat in `cor_heat()`~~ (gone with superheat, 2026-12-08), and ~~literal data in `read_tsv()` without `I()` in the `multivariate_ci()` example (readr 2.2.0)~~ (the example now uses `tri2cor()`, 2026-12-08)
- [x] `@return` for the ten functions without one (inconsistency 3; done 2026-12-07)
- [x] Short titles for `ggsvg()` and `pdf2svg()` (inconsistency 24; done 2026-12-07)
- [x] Replace `library()` calls in examples with `pkg::fun()` (inconsistency 13; done 2026-12-07)
- [x] Group the pkgdown reference index by family (done 2026-12-22 in `_pkgdown.yml`; `pkgdown::build_reference_index()` stops and names any page left out)
- [x] Rewrite the DESCRIPTION `Title` and `Description` to say what the package covers (done 2026-12-22)

## Code quality

- [x] `T`/`F` → `TRUE`/`FALSE` throughout `R/main.R` (inconsistency 11; done 2026-12-07)
- [x] Rewrite `R/main.R` error messages to COND-1/COND-2 (inconsistency 12; done 2026-12-07)
- [x] `pdf2svg()`: `system2()` + `shQuote()` + `Sys.which()` check (inconsistency 16; done 2026-12-07)
- [x] `paste_matrix_from_clipboard()`: return the code invisibly; it also uses `utils::readClipboard()`, which is Windows only (use clipr, already in Suggests) (inconsistency 17; done 2026-12-07)
- [x] `pvalueAPA()`: vectorize it, and decide how to round values near .05 (inconsistency 25; done 2026-12-13 in `p_value_apa()`: three decimals when two would round to .05 or across it, `alpha` argument)
- [x] `expect_subset()`: check that testthat is installed (inconsistency 27; done 2026-12-08)

## Dependencies

- [x] Move single-use packages from Imports to Suggests with checks, or replace them with base R (inconsistency 14; done 2026-12-08: Imports from 25 packages to 16)
- [x] `cor_heat()`: rewrite with ggplot2 (`geom_tile()` + dendrograms from `stats::hclust()`) and drop superheat (inconsistency 15; done 2026-12-08)
- [x] Remove `ggarrow` and `Remotes`; nothing used it (the rest of inconsistency 15; done 2026-12-22)

## Tests

- [x] Fix the "expect_subest" typo in `test-main.R` (done 2026-12-07)
- [x] Tests for the formatters first: `pvalueAPA()`, `proportion2percentile()`, `proportion_round()`, `cor_text()`, `snake2subscript()` (done 2026-12-07; `pvalueAPA(1)` and `snake2subscript()` bugs fixed along the way)
- [x] Tests for the matrix helpers: `cor2pcor()`, `df2matrix()`, `lm_matrix()`, `tri2cor()`, `latexarray()`, `insert_latex_color()` (done 2026-12-07)
- [x] Structural tests for the plot functions (TEST-5) (done 2026-12-07 for `plotnorm()`, `modregplot()`, `geom_richlabel()`, and `plot_loading()`)
- [x] Tests for `cor_heat()` (done 2026-12-08) and `parallel_analysis()` (done 2026-12-22)
- [x] `tests/testthat/test-conventions.R` for the *Checkable* rules (NAME-1, ARG-3, ARG-5, DOC-1, DOC-6) (done 2026-12-22)

## Availability

- [x] Options are named `WJSmisc.availability.*`, with the package name first (ARG-6; decided and done 2026-12-22, before the first release with `availability()`, so the old names are not read)
- [ ] Ideas: exclude holidays from a calendar of holidays; output formats other than plain text (e.g., a Markdown list); an `exclude_titles` pattern for events to treat as free

## Ideas / backlog

<!-- New ideas go here until they get a priority -->

## Done

<!-- Move finished items here at release time -->

### 0.3 → next release

- [x] `availability()` and `availability_check()`: open times from `.ics` calendars, with recurrences, exceptions, time zones, DST, buffers, and protected times (c95279d)
- [x] Removed Codecov (c95279d)
- [x] `str_wrap_equal()` (ca14dac)
