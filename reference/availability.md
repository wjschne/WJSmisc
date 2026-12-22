# List open times from a calendar, ready to paste into an email

Reads one or more iCalendar (`.ics`) files or links (Outlook, Google,
Apple, etc.), finds the open stretches within working hours over the
next few workdays, and formats them as plain text. The text is printed
and, by default, copied to the clipboard.

## Usage

``` r
availability(
  calendar = getOption("WJSmisc.availability.calendar", default_calendar()),
  days = getOption("WJSmisc.availability.days", 3),
  work_hours = getOption("WJSmisc.availability.work_hours", c("09:00", "17:00")),
  min_minutes = getOption("WJSmisc.availability.min_minutes", 30),
  buffer = getOption("WJSmisc.availability.buffer", 0),
  notice = getOption("WJSmisc.availability.notice", 60),
  round_to = getOption("WJSmisc.availability.round_to", 15),
  protect = getOption("WJSmisc.availability.protect", NULL),
  skip_dates = NULL,
  weekends = FALSE,
  start_date = Sys.Date(),
  tentative_busy = TRUE,
  tz = getOption("WJSmisc.availability.tz", Sys.timezone()),
  tz_label = default_tz_label(tz, dates),
  show_full_days = FALSE,
  copy = interactive()
)
```

## Arguments

- calendar:

  Path(s) or URL(s) to .ics files. Several calendars are merged.

- days:

  Number of workdays to list.

- work_hours:

  Start and end of the workday, as 24-hour "HH:MM" times.

- min_minutes:

  Shortest open slot worth offering.

- buffer:

  Minutes of padding to keep before and after each meeting.

- notice:

  Minimum minutes from now before a slot can start (today only).

- round_to:

  Snap slot edges to this many minutes (e.g., 15 or 30).

- protect:

  Daily times never to offer, as 24-hour times, e.g.
  `c("12:00-13:00", "16:30-17:00")`; `NULL` protects none.

- skip_dates:

  Dates to leave out entirely (e.g., travel days).

- weekends:

  Include Saturday and Sunday?

- start_date:

  First date to consider.

- tentative_busy:

  Treat "tentative" meetings as busy?

- tz:

  Time zone in which to report times.

- tz_label:

  Text for the time-zone note; `NULL` to omit. By default, the name of
  the time zone on the dates reported, such as "Eastern" or "BST"
  ("GMT/BST" if the clocks change between them).

- show_full_days:

  List days with no openings as "No availability"?

- copy:

  Copy the result to the clipboard (requires the clipr package)?

## Value

The text, invisibly.

## Details

The output looks like this:

    Thursday, Oct 15: 1:00-2:30 pm, 3:30-5:00 pm
    Friday, Oct 16: 9:00-11:00 am
    (All times Eastern)

Events marked cancelled, transparent ("show as free"), or Outlook's Free
and Working Elsewhere are ignored. Recurring events (daily, weekly,
monthly, yearly), skipped occurrences, and rescheduled single
occurrences are handled.

Most arguments take their defaults from
[`options()`](https://rdrr.io/r/base/options.html), so they can be set
once in `.Rprofile`. Each option is named `WJSmisc.availability.`
followed by the argument: `WJSmisc.availability.calendar`,
`WJSmisc.availability.days`, `WJSmisc.availability.work_hours`,
`WJSmisc.availability.min_minutes`, `WJSmisc.availability.buffer`,
`WJSmisc.availability.notice`, `WJSmisc.availability.round_to`,
`WJSmisc.availability.protect`, and `WJSmisc.availability.tz`. If the
`WJSmisc.availability.calendar` option is not set, the
`AVAILABILITY_CALENDAR` environment variable is used (several sources
may be separated by `;`).

## Examples

``` r
ics <- system.file("extdata", "sample.ics", package = "WJSmisc")
availability(ics, start_date = Sys.Date() + 1, copy = FALSE)
#> Wednesday, Dec 23: 9:00 am–2:00 pm, 2:30–5:00 pm
#> Thursday, Dec 24: 9:00 am–2:00 pm, 2:30–5:00 pm
#> Friday, Dec 25: 9:00 am–2:00 pm, 2:30–5:00 pm
#> (All times UTC) 

# Pad meetings by 15 minutes and keep lunch free
availability(ics, start_date = Sys.Date() + 1, buffer = 15,
             protect = "12:00-13:00", copy = FALSE)
#> Wednesday, Dec 23: 9:00 am–12:00 pm, 1:00–1:45 pm, 2:45–5:00 pm
#> Thursday, Dec 24: 9:00 am–12:00 pm, 1:00–1:45 pm, 2:45–5:00 pm
#> Friday, Dec 25: 9:00 am–12:00 pm, 1:00–1:45 pm, 2:45–5:00 pm
#> (All times UTC) 
```
