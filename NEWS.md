# WJSmisc 0.3.0.9000

## Breaking changes

* Error messages in `cor_ellipse()`, `get_quote()`, `rbeta_ms()`,
  `rotate2dmatrix()`, `tri2cor()`, and `vector_angle()` are reworded: they
  name the argument, say what was wrong, and no longer show the call. Code
  that matches the old message text needs updating.
* `paste_matrix_from_clipboard()` reads the clipboard with the clipr package
  (now needed, instead of the Windows-only `utils::readClipboard()`), returns
  the inserted code invisibly, and writes code that uses
  `readr::read_tsv(I(...))` and the native pipe.

## New functions

* `availability()` lists open times from one or more iCalendar (`.ics`)
  calendars, ready to paste into an email. It handles recurring events,
  skipped and rescheduled occurrences, time zones, daylight saving time,
  buffers around meetings, and protected times. `availability_check()`
  summarizes what a calendar contains, without meeting details, for
  troubleshooting.
* `str_wrap_equal()` wraps text into lines of about equal length.

## Bug fixes

* `availability()` gives a clear error when no days are left to report
  (e.g., a `start_date` in the past), instead of failing inside
  `as.POSIXct()`.
* `cor_ellipse()` with a single `sd` value (e.g., `sd = 2`) no longer fails;
  the value was copied into `mean` instead of `sd`.
* `eqn2svg()` URL-encodes the equation and gives a clear error when the
  rendering service fails or blocks the request. (As of December 2026, the
  service blocks scripted requests, so `eqn2svg()` cannot render.)
* `get_quote()`:
  * works on files without cross-references (it used to fail);
  * numbers cross-references with the right labels (`@thm-` gave "Lemma",
    `@lem-` gave "Corollary", and so on; `@tbl-` and `apatb-` now give
    "Table");
  * handles references followed by punctuation, such as `(see @fig-gain);`,
    which used to cause a regular-expression error;
  * finds a span by its own brackets, so an earlier link on the same line no
    longer leaks into the result, and spans with citations or line breaks
    work;
  * no longer ends div text with `> `, and without `blockquote` joins div
    lines with line breaks instead of running them together.
* `pdf2svg()` works outside Windows (it used `shell()`), handles file names
  with spaces, and gives a clear error when the pdf2svg program is missing.
* `plot_loading()` no longer gives tidyselect deprecation warnings.
* `pvalueAPA(1)` gives `"1.00"` instead of `"1.."`, and
  `pvalueAPA(p, maxdigits = 4)` for very small `p` gives `"<.0001"` instead
  of `"<1e-04"`.
* `rbeta_ms()`'s error for a `sigma` that is too large states the right
  limit, `sqrt(mu * (1 - mu))`.
* `snake2subscript()` leaves names without the separator alone (`"y"` gave
  `"y</sub>"`) and treats `sep` as plain text (`sep = "."` matched any
  character).
* `rotate2dmatrix()` with an `origin` matrix of one row per point no longer
  rearranges the origins.

## Documentation

* Every help page for a WJSmisc function has examples and a description of
  its return value.
  Examples that need outside programs, files, the internet, or RStudio are
  not run.
* `availability()`'s help page has its own title and lists each argument
  once.
* `signs_centered()`'s help page says which graphics devices can draw its
  labels; `pdf(encoding = "ISOLatin1")`, which `R CMD check` uses, cannot.
