# Check what availability() sees in a calendar

Summarizes an .ics calendar for troubleshooting
[`availability()`](https://wjschne.github.io/WJSmisc/reference/availability.md).
Only counts, dates, and time-zone names are shown (no meeting titles,
people, locations, or descriptions), and calendar links are shortened,
so the output can be shared safely.

## Usage

``` r
availability_check(
  calendar = getOption("WJSmisc.availability.calendar", default_calendar()),
  start_date = Sys.Date(),
  days = 7,
  tz = getOption("WJSmisc.availability.tz", Sys.timezone())
)
```

## Arguments

- calendar:

  Path(s) or URL(s) to .ics files. Several calendars are merged.

- start_date:

  First date to consider.

- days:

  Number of days, starting at `start_date`, in which to count busy
  blocks.

- tz:

  Time zone in which to report times.

## Value

A list of the counts for each calendar, invisibly.

## Examples

``` r
ics <- system.file("extdata", "sample.ics", package = "WJSmisc")
availability_check(ics, start_date = "2026-10-16")
#> Calendar: sample.ics
#>   Lines read: 70
#>   Events: 9 (repeating series: 4; edited single occurrences: 1; missing a start time: 0)
#>   Marked as: busy 6, tentative 0, free 2, cancelled 1
#>   Free/busy markings:
#>     TRANSP=(NONE) BUSYSTATUS=(NONE): 7
#>     TRANSP=(NONE) BUSYSTATUS=FREE: 1
#>     TRANSP=TRANSPARENT BUSYSTATUS=(NONE): 1
#>   Repeating series: 4 (ended before Oct 16: 0; no end date: 4)
#>     Still running, by marking: busy 4, tentative 0, free 0, cancelled 0
#>   Event start dates: 2026-09-01 to 2027-01-05 (unreadable: 0)
#>   Time zones: Eastern Standard Time -> America/New_York; (UTC-05:00) Eastern Time (US & Canada) -> America/New_York; America/New_York -> America/New_York
#>   Busy blocks, Oct 16 to Oct 22: 8
#>     Fri Oct 16: 2
#>     Sat Oct 17: 0
#>     Sun Oct 18: 0
#>     Mon Oct 19: 2
#>     Tue Oct 20: 1
#>     Wed Oct 21: 1
#>     Thu Oct 22: 2
```
