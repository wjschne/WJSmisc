ics <- system.file("extdata", "sample.ics", package = "WJSmisc")

# Fix the clock before every date used below, so the tests do not depend on
# when they run (TEST-3). Like Sys.time(), the time has no time zone attached.
local_mocked_bindings(
  current_time = function() {
    .POSIXct(as.numeric(as.POSIXct("2026-10-01 08:00", tz = "America/New_York")))
  }
)

# Split output into lines, with the en dash shown as "-" for readability
avail_lines <- function(..., calendar = ics) {
  x <- availability(calendar, tz = "America/New_York", copy = FALSE, ...)
  gsub(intToUtf8(8211), "-", strsplit(x, "\n")[[1]])
}

test_that("availability handles recurrences, exceptions, and free events", {
  expect_equal(
    avail_lines(days = 4, start_date = "2026-10-16"),
    c("Friday, Oct 16: 9:00-11:00 am, 12:30-5:00 pm",
      "Monday, Oct 19: 9:30 am-3:00 pm, 4:00-5:00 pm",
      "Tuesday, Oct 20: 9:30 am-5:00 pm",
      "Wednesday, Oct 21: 9:30 am-5:00 pm",
      "(All times Eastern)")
  )
})

test_that("availability applies buffers, protected times, and DST", {
  expect_equal(
    avail_lines(days = 2, start_date = "2026-11-19", buffer = 10,
                protect = "12:00-13:00", tz_label = NULL),
    c("Thursday, Nov 19: 9:45 am-12:00 pm, 2:45-5:00 pm",
      "Friday, Nov 20: 9:45-10:45 am, 1:00-5:00 pm")
  )
})

test_that("availability errors without a calendar", {
  withr::local_options(WJSmisc.availability.calendar = NULL)
  withr::local_envvar(AVAILABILITY_CALENDAR = "")
  expect_error(availability(copy = FALSE), "calendar")
})

test_that("availability explains when no days are left to report", {
  local_mocked_bindings(
    current_time = function() as.POSIXct("2026-12-06 12:00", tz = "America/New_York")
  )
  expect_error(avail_lines(days = 1, start_date = "2026-10-16"),
               "No days to report.*later `start_date`")
  # Today still counts until the workday ends
  expect_match(avail_lines(days = 1, start_date = "2026-12-07",
                           tz_label = NULL),
               "^Monday, Dec 7")
})

test_that("availability explains unreadable or non-calendar sources", {
  expect_error(availability(file.path(tempdir(), "...", "calendar.ics"),
                            copy = FALSE),
               "placeholder")
  not_ics <- withr::local_tempfile(lines = "<html></html>")
  expect_error(availability(not_ics, copy = FALSE), "ICS link")
})

test_that("an unreadable event warns instead of stopping", {
  bad <- withr::local_tempfile(fileext = ".ics", lines = c(
    "BEGIN:VCALENDAR", "BEGIN:VEVENT", "UID:bad",
    "DTSTART:not-a-date", "DTEND:not-a-date",
    "END:VEVENT", "END:VCALENDAR"))
  w <- capture_warnings(
    x <- availability(bad, days = 1, start_date = "2026-10-16",
                      tz = "America/New_York", copy = FALSE))
  expect_match(w, "could not be read", all = FALSE)
  expect_match(w, "No busy times", all = FALSE)
  expect_match(x, "Friday, Oct 16: 9:00")
})

test_that("availability_check summarizes without exposing details", {
  out <- NULL
  printed <- capture.output(
    out <- availability_check(ics, start_date = "2026-10-16", days = 7)
  )
  expect_equal(out[[1]]$events, 9)
  expect_equal(out[[1]]$busy_blocks, 8)
  expect_equal(as.vector(out[[1]]$status), c(6, 0, 2, 1))
  expect_false(any(grepl("Standup|Team mtg", printed)))
  expect_equal(
    mask_link("https://outlook.office365.com/owa/calendar/id/SECRET/calendar.ics"),
    "https://outlook.office365.com/.../calendar.ics")
})

test_that("Outlook-style series with a UTC end date expand without warnings", {
  cal <- withr::local_tempfile(fileext = ".ics", lines = c(
    "BEGIN:VCALENDAR", "BEGIN:VEVENT", "UID:semester",
    "DTSTART;TZID=Eastern Standard Time:20260825T100000",
    "DTEND;TZID=Eastern Standard Time:20260825T113000",
    "RRULE:FREQ=WEEKLY;UNTIL=20261211T150000Z;INTERVAL=1;BYDAY=TU,TH;WKST=SU",
    "X-MICROSOFT-CDO-BUSYSTATUS:BUSY",
    "END:VEVENT", "END:VCALENDAR"))
  expect_no_warning(
    x <- avail_lines(calendar = cal, days = 2, start_date = "2026-10-20",
                     tz_label = NULL))
  expect_equal(x, c("Tuesday, Oct 20: 9:00-10:00 am, 11:30 am-5:00 pm",
                    "Wednesday, Oct 21: 9:00 am-5:00 pm"))
})

test_that("availability warns when the calendar has no busy times", {
  empty <- withr::local_tempfile(fileext = ".ics",
                                 lines = c("BEGIN:VCALENDAR", "END:VCALENDAR"))
  expect_warning(availability(empty, days = 1, start_date = "2026-10-16",
                              copy = FALSE),
                 "availability_check")
})

one_meeting <- function(tzid, start, end, vtimezone = NULL) {
  withr::local_tempfile(fileext = ".ics", .local_envir = parent.frame(),
    lines = c("BEGIN:VCALENDAR", vtimezone,
              "BEGIN:VEVENT", "UID:tz-test",
              paste0("DTSTART;TZID=", tzid, ":", start),
              paste0("DTEND;TZID=", tzid, ":", end),
              "END:VEVENT", "END:VCALENDAR"))
}

test_that("Alberta Standard Time is read as Mountain time", {
  cal <- one_meeting("Alberta Standard Time", "20261020T090000", "20261020T100000")
  expect_no_warning(
    x <- avail_lines(calendar = cal, days = 1, start_date = "2026-10-20",
                     tz_label = NULL))
  expect_equal(x, "Tuesday, Oct 20: 9:00-11:00 am, 12:00-5:00 pm")
})

test_that("unrecognized zone names use the calendar's own definition", {
  vtz <- c("BEGIN:VTIMEZONE", "TZID:Custom Zone For Testing",
           "BEGIN:STANDARD", "DTSTART:16010101T020000",
           "TZOFFSETFROM:-0600", "TZOFFSETTO:-0700", "END:STANDARD",
           "BEGIN:DAYLIGHT", "DTSTART:16010101T020000",
           "TZOFFSETFROM:-0700", "TZOFFSETTO:-0600", "END:DAYLIGHT",
           "END:VTIMEZONE")
  cal <- one_meeting("Custom Zone For Testing", "20261020T110000",
                     "20261020T120000", vtz)
  expect_no_warning(
    x <- avail_lines(calendar = cal, days = 1, start_date = "2026-10-20",
                     tz_label = NULL))
  expect_equal(x, "Tuesday, Oct 20: 9:00 am-1:00 pm, 2:00-5:00 pm")
})

test_that("a zone with no definition warns only once", {
  cal <- one_meeting("Nowhere Standard Time", "20261020T110000",
                     "20261020T120000")
  w1 <- capture_warnings(avail_lines(calendar = cal, days = 1,
                                     start_date = "2026-10-20"))
  w2 <- capture_warnings(avail_lines(calendar = cal, days = 1,
                                     start_date = "2026-10-20"))
  expect_length(grep("Nowhere Standard Time", w1), 1)
  expect_length(grep("Nowhere Standard Time", w2), 0)
})

test_that("series limited by COUNT stop at the right occurrence", {
  series <- function(count) {
    withr::local_tempfile(fileext = ".ics", .local_envir = parent.frame(),
      lines = c("BEGIN:VCALENDAR", "BEGIN:VEVENT", "UID:count",
                "DTSTART;TZID=America/New_York:20261006T100000",
                "DTEND;TZID=America/New_York:20261006T110000",
                paste0("RRULE:FREQ=WEEKLY;COUNT=", count),
                "END:VEVENT", "END:VCALENDAR"))
  }
  # Weekly from Oct 6: the 3rd meeting is Oct 20, the 2nd is Oct 13
  expect_equal(
    avail_lines(calendar = series(3), days = 1, start_date = "2026-10-20",
                tz_label = NULL),
    "Tuesday, Oct 20: 9:00-10:00 am, 11:00 am-5:00 pm")
  w <- capture_warnings(
    x <- avail_lines(calendar = series(2), days = 1,
                     start_date = "2026-10-20", tz_label = NULL))
  expect_equal(x, "Tuesday, Oct 20: 9:00 am-5:00 pm")
})

test_that("defaults come from the WJSmisc.availability.* options", {
  run <- function(...) {
    utils::capture.output(
      availability(..., start_date = "2026-10-16", copy = FALSE))
  }
  # Every value differs from its default
  settings <- list(calendar = ics, days = 2, work_hours = c("08:00", "18:00"),
                   min_minutes = 45, buffer = 10, notice = 120, round_to = 30,
                   protect = "12:00-13:00", tz = "UTC")
  expected <- do.call(run, settings)
  expect_false(identical(run(ics), expected))
  withr::local_options(
    stats::setNames(settings, paste0("WJSmisc.availability.", names(settings))))
  expect_equal(run(), expected)

  # Each option is read by the argument it is named for
  defaults <- lapply(formals(availability)[names(settings)], eval)
  expect_equal(defaults, settings)
  defaults <- lapply(formals(availability_check)[c("calendar", "tz")], eval)
  expect_equal(defaults, settings[c("calendar", "tz")])
})

test_that("secret links are never shown in full", {
  secret <- "S3CRET"
  links <- paste0(c("https://example.com/S3CRET",
                    "https://example.com/S3CRET.ics",
                    "https://example.com/feed/calendar.ics?token=S3CRET",
                    "https://example.com?key=S3CRET/x",
                    "https://me:S3CRET@example.com/calendar.ics#S3CRET",
                    "webcal://example.com/private-S3CRET/basic.ics",
                    "HTTPS://example.com/S3CRET/calendar.ics",
                    "example.com/private-S3CRET/basic.ics?token=S3CRET"))
  masked <- vapply(links, mask_link, "", USE.NAMES = FALSE)
  expect_false(any(grepl(secret, masked)))
  # The site and common file names are still shown
  expect_equal(masked[3], "https://example.com/.../calendar.ics")
  expect_equal(masked[1], "https://example.com/...")

  # Nor in the reason R gives, where webcal links have become https
  reason <- "cannot open URL 'https://example.com/private-S3CRET/basic.ics'"
  expect_equal(mask_text(reason, links[6]),
               "cannot open URL 'https://example.com/.../basic.ics'")

  # Nor in the errors themselves (nothing listens on port 1)
  link <- "http://127.0.0.1:1/private-S3CRET/basic.ics?token=S3CRET"
  for (f in list(function() availability(link, copy = FALSE),
                 function() availability_check(link))) {
    message <- conditionMessage(expect_error(f(), "Could not read"))
    expect_no_match(message, secret)
    expect_match(message, "127.0.0.1:1/.../basic.ics", fixed = TRUE)
  }
  folder <- withr::local_tempdir(pattern = "S3CRET")
  page <- file.path(folder, "page.html")
  writeLines("<html></html>", page)
  message <- conditionMessage(expect_error(availability(page, copy = FALSE)))
  expect_no_match(message, secret)
  expect_match(message, "page.html", fixed = TRUE)
})

test_that("availability explains settings it cannot use", {
  run <- function(...) {
    availability(ics, start_date = "2026-10-16", copy = FALSE, ...)
  }
  # Each of these used to be ignored or misread without a warning
  for (protect in list("noon", "12-13", "13:00-12:00", "12:00", NA,
                       c("12:00-13:00", "25:00-26:00"))) {
    expect_error(run(protect = protect), "`protect` must give a start")
  }
  for (hours in list(c("9", "5"), c("17:00", "09:00"), c("9am", "5pm"))) {
    expect_error(run(work_hours = hours), "`work_hours` must give a start")
  }
  expect_error(run(work_hours = "09:00"), "`work_hours` must have 2 times")
  for (days in list(0, -1, 2.5, NA, "3", 1:2)) {
    expect_error(run(days = days), "`days` must be one whole number")
    expect_error(availability_check(ics, days = days),
                 "`days` must be one whole number")
  }
  expect_error(run(round_to = 0), "`round_to` must be one number, 1 or more")
  expect_error(run(buffer = -5), "`buffer` must be one number, 0 or more")

  # Forms that already worked still do
  expected <- avail_lines(days = 2, start_date = "2026-10-16",
                          protect = "12:00-13:00")
  expect_equal(avail_lines(days = 2, start_date = "2026-10-16",
                           work_hours = c("9:00", "17:00"),
                           protect = "12:00 - 13:00"), expected)
  expect_no_error(avail_lines(work_hours = c("00:00", "24:00"),
                              protect = character()))
})

test_that("the time-zone note fits the dates listed, not today", {
  note <- function(start_date, days = 1, tz = "Europe/London") {
    text <- NULL
    utils::capture.output(
      text <- suppressWarnings(
        availability(ics, start_date = start_date, days = days, tz = tz,
                     copy = FALSE)))
    sub(".*\\(All times (.*)\\)$", "\\1", text)
  }
  expect_equal(note("2027-07-05"), "BST")
  expect_equal(note("2027-01-04"), "GMT")
  # British clocks change on Sunday, March 28, 2027. From Saturday, the first
  # day listed is Monday; from Friday, the days are on both sides.
  expect_equal(note("2027-03-27"), "BST")
  expect_equal(note("2027-03-26", days = 2), "GMT/BST")
  expect_equal(note("2027-07-05", tz = "America/New_York"), "Eastern")
})
