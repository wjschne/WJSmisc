#' List open times from a calendar, ready to paste into an email
#'
#' Reads one or more iCalendar (`.ics`) files or links (Outlook, Google,
#' Apple, etc.), finds the open stretches within working hours over the next
#' few workdays, and formats them as plain text. The text is printed and, by
#' default, copied to the clipboard.
#'
#' The output looks like this:
#'
#' ```
#' Thursday, Oct 15: 1:00-2:30 pm, 3:30-5:00 pm
#' Friday, Oct 16: 9:00-11:00 am
#' (All times Eastern)
#' ```
#'
#' Events marked cancelled, transparent ("show as free"), or Outlook's Free
#' and Working Elsewhere are ignored. Recurring events (daily, weekly,
#' monthly, yearly), skipped occurrences, and rescheduled single occurrences
#' are handled.
#'
#' Most arguments take their defaults from [options()], so they can be set
#' once in `.Rprofile`. Each option is named `WJSmisc.availability.` followed by
#' the argument: `WJSmisc.availability.calendar`, `WJSmisc.availability.days`,
#' `WJSmisc.availability.work_hours`, `WJSmisc.availability.min_minutes`,
#' `WJSmisc.availability.buffer`, `WJSmisc.availability.notice`,
#' `WJSmisc.availability.round_to`, `WJSmisc.availability.protect`, and
#' `WJSmisc.availability.tz`. If the `WJSmisc.availability.calendar` option is
#' not set, the `AVAILABILITY_CALENDAR` environment variable is used (several
#' sources may be separated by `;`).
#'
#' @param calendar Path(s) or URL(s) to .ics files. Several calendars are merged.
#' @param days Number of workdays to list.
#' @param work_hours Start and end of the workday, as 24-hour "HH:MM" times.
#' @param min_minutes Shortest open slot worth offering.
#' @param buffer Minutes of padding to keep before and after each meeting.
#' @param notice Minimum minutes from now before a slot can start (today only).
#' @param round_to Snap slot edges to this many minutes (e.g., 15 or 30).
#' @param protect Daily times never to offer, as 24-hour times, e.g.
#'   `c("12:00-13:00", "16:30-17:00")`; `NULL` protects none.
#' @param skip_dates Dates to leave out entirely (e.g., travel days).
#' @param weekends Include Saturday and Sunday?
#' @param start_date First date to consider.
#' @param tentative_busy Treat "tentative" meetings as busy?
#' @param tz Time zone in which to report times.
#' @param tz_label Text for the time-zone note; `NULL` to omit. By default, the
#'   name of the time zone on the dates reported, such as "Eastern" or "BST"
#'   ("GMT/BST" if the clocks change between them).
#' @param show_full_days List days with no openings as "No availability"?
#' @param copy Copy the result to the clipboard (requires the clipr package)?
#' @return The text, invisibly.
#' @export
#' @examples
#' ics <- system.file("extdata", "sample.ics", package = "WJSmisc")
#' availability(ics, start_date = Sys.Date() + 1, copy = FALSE)
#'
#' # Pad meetings by 15 minutes and keep lunch free
#' availability(ics, start_date = Sys.Date() + 1, buffer = 15,
#'              protect = "12:00-13:00", copy = FALSE)
availability <- function(
    calendar = getOption("WJSmisc.availability.calendar", default_calendar()),
    days = getOption("WJSmisc.availability.days", 3),
    work_hours = getOption("WJSmisc.availability.work_hours",
                           c("09:00", "17:00")),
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
    copy = interactive()) {
  if (is.null(calendar)) {
    stop("Supply `calendar` (an .ics file or URL), set ",
         "options(WJSmisc.availability.calendar = ...), or set the ",
         "AVAILABILITY_CALENDAR environment variable.", call. = FALSE)
  }
  check_number(days, "days", at_least = 1, whole = TRUE)
  check_number(min_minutes, "min_minutes")
  check_number(buffer, "buffer")
  check_number(notice, "notice")
  check_number(round_to, "round_to", at_least = 1)
  if (length(work_hours) != 2) {
    stop("`work_hours` must have 2 times, the start and end of the workday, ",
         "such as c(\"09:00\", \"17:00\").", call. = FALSE)
  }
  check_time_range(work_hours, "work_hours", "c(\"09:00\", \"17:00\")")
  for (p in protect) {
    check_time_range(strsplit(as.character(p), "-", fixed = TRUE)[[1]],
                     "protect", "\"12:00-13:00\"")
  }

  now <- current_time()
  start_date <- as.Date(start_date)
  skip_dates <- as.Date(skip_dates)

  # Pick the dates to report on
  candidates <- seq(start_date, by = "day", length.out = days * 3 + 14)
  dates <- as.Date(character())
  for (i in seq_along(candidates)) {
    d <- candidates[i]
    wd <- as.POSIXlt(d)$wday
    if (!weekends && wd %in% c(0, 6)) next
    if (d %in% skip_dates) next
    day_end <- as.POSIXct(paste(d, work_hours[2]), tz = tz)
    if (day_end <= now + notice * 60) next
    dates <- c(dates, d)
    if (length(dates) == days) break
  }
  if (length(dates) == 0) {
    stop("No days to report: every day from `start_date` (",
         format(start_date), ") to ", format(max(candidates)),
         " has already ended, falls on a weekend, or is in `skip_dates`. ",
         "Use a later `start_date`.", call. = FALSE)
  }

  win_start <- as.POSIXct(paste(min(dates), "00:00"), tz = tz)
  win_end <- as.POSIXct(paste(max(dates) + 1, "00:00"), tz = tz)

  busy <- do.call(rbind, lapply(calendar, function(cal) {
    busy_times(read_ics(cal), win_start, win_end, tz, tentative_busy)
  }))
  if (nrow(busy) == 0) {
    warning("No busy times were found in the calendar for these dates, so ",
            "every day looks open. Run availability_check() to see what ",
            "the calendar contains.", call. = FALSE)
  }

  lines <- character()
  for (i in seq_along(dates)) {
    d <- dates[i]
    slots <- free_slots(d, busy, work_hours, tz, min_minutes, buffer,
                        notice, round_to, protect, now)
    label <- format_day(d)
    if (nrow(slots) == 0) {
      if (show_full_days) lines <- c(lines, paste0(label, ": No availability"))
      next
    }
    ranges <- mapply(format_range, slots$start, slots$end)
    lines <- c(lines, paste0(label, ": ", paste(ranges, collapse = ", ")))
  }
  if (length(lines) == 0) lines <- "No open times found in that window."
  if (!is.null(tz_label)) lines <- c(lines, paste0("(All times ", tz_label, ")"))

  text <- paste(lines, collapse = "\n")
  cat(text, "\n")
  if (copy && requireNamespace("clipr", quietly = TRUE) &&
      clipr::clipr_available()) {
    clipr::write_clip(text)
    message("Copied to clipboard.")
  }
  invisible(text)
}

#' Check what availability() sees in a calendar
#'
#' Summarizes an .ics calendar for troubleshooting [availability()]. Only
#' counts, dates, and time-zone names are shown (no meeting titles, people,
#' locations, or descriptions), and calendar links are shortened, so the
#' output can be shared safely.
#'
#' @inheritParams availability
#' @param days Number of days, starting at `start_date`, in which to count
#'   busy blocks.
#' @return A list of the counts for each calendar, invisibly.
#' @export
#' @examples
#' ics <- system.file("extdata", "sample.ics", package = "WJSmisc")
#' availability_check(ics, start_date = "2026-10-16")
availability_check <- function(
    calendar = getOption("WJSmisc.availability.calendar", default_calendar()),
    start_date = Sys.Date(),
    days = 7,
    tz = getOption("WJSmisc.availability.tz", Sys.timezone())) {
  if (is.null(calendar)) {
    stop("No calendar found. Set the AVAILABILITY_CALENDAR environment ",
         "variable or options(WJSmisc.availability.calendar = ...).", call. = FALSE)
  }
  check_number(days, "days", at_least = 1, whole = TRUE)
  start_date <- as.Date(start_date)
  win_start <- as.POSIXct(format(start_date), tz = tz)
  win_end <- as.POSIXct(format(start_date + days), tz = tz)

  out <- lapply(calendar, function(cal) {
    events <- read_ics(cal)
    has_start <- vapply(events, function(e) !is.null(e$DTSTART), TRUE)
    status <- vapply(events, event_status, "")
    tzids <- unique(unlist(lapply(events, function(e) e$DTSTART$params$TZID)))
    starts <- do.call(c, lapply(events[has_start], function(e) {
      tryCatch(parse_ics_time(e$DTSTART, tz)$time[1],
               error = function(err) .POSIXct(NA_real_, tz = tz))
    }))
    problems <- NULL
    busy <- withCallingHandlers(
      busy_times(events, win_start, win_end, tz, tentative_busy = TRUE),
      warning = function(w) {
        problems <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    )
    busy_days <- table(factor(format(busy$start, "%a %b %d", tz = tz),
                              levels = format(start_date + 0:(days - 1),
                                              "%a %b %d")))

    cat("Calendar: ", mask_link(cal), "\n", sep = "")
    cat("  Lines read: ", attr(events, "n_lines"), "\n", sep = "")
    cat("  Events: ", length(events),
        " (repeating series: ",
        sum(vapply(events, function(e) !is.null(e$RRULE), TRUE)),
        "; edited single occurrences: ",
        sum(vapply(events, function(e) !is.null(e[["RECURRENCE-ID"]]), TRUE)),
        "; missing a start time: ", sum(!has_start), ")\n", sep = "")
    tab <- table(factor(status, c("busy", "tentative", "free", "cancelled")))
    cat("  Marked as: ", paste(names(tab), tab, collapse = ", "), "\n", sep = "")
    # Why events count as free, and whether repeating series are still running
    marks <- vapply(events, function(e) {
      paste0("TRANSP=", toupper(e$TRANSP$value %||% "(none)"),
             " BUSYSTATUS=",
             toupper(e[["X-MICROSOFT-CDO-BUSYSTATUS"]]$value %||% "(none)"))
    }, "")
    mtab <- sort(table(marks), decreasing = TRUE)
    cat("  Free/busy markings:\n    ",
        paste0(names(mtab), ": ", mtab, collapse = "\n    "), "\n", sep = "")
    series_end <- do.call(c, lapply(events, function(e) {
      if (is.null(e$RRULE)) return(as.Date(NA))
      until <- regmatches(e$RRULE$value,
                          regexpr("(?<=UNTIL=)[0-9]{8}", e$RRULE$value, perl = TRUE))
      if (length(until)) as.Date(until, "%Y%m%d") else as.Date(Inf)
    }))
    is_series <- !is.na(series_end)
    cat("  Repeating series: ", sum(is_series), " (ended before ",
        format(start_date, "%b %d"), ": ",
        sum(series_end[is_series] < start_date), "; no end date: ",
        sum(is.infinite(series_end[is_series])), ")\n", sep = "")
    by_status <- table(factor(status[is_series & series_end >= start_date],
                              c("busy", "tentative", "free", "cancelled")))
    cat("    Still running, by marking: ",
        paste(names(by_status), by_status, collapse = ", "), "\n", sep = "")
    if (any(!is.na(starts))) {
      cat("  Event start dates: ", format(min(starts, na.rm = TRUE), "%Y-%m-%d"),
          " to ", format(max(starts, na.rm = TRUE), "%Y-%m-%d"),
          " (unreadable: ", sum(is.na(starts)), ")\n", sep = "")
    }
    if (length(tzids)) {
      resolved <- vapply(tzids, resolve_tz, "", fallback = "UNKNOWN",
                         warn = FALSE)
      cat("  Time zones: ", paste0(tzids, " -> ", resolved, collapse = "; "),
          "\n", sep = "")
    }
    cat("  Busy blocks, ", format(start_date, "%b %d"), " to ",
        format(start_date + days - 1, "%b %d"), ": ", nrow(busy), "\n", sep = "")
    cat("    ", paste(names(busy_days), busy_days, sep = ": ", collapse = "\n    "),
        "\n", sep = "")
    if (!is.null(problems)) cat("  Problem: ", problems, "\n", sep = "")
    invisible(list(source = mask_link(cal), lines = attr(events, "n_lines"),
                   events = length(events), status = tab,
                   time_zones = tzids, busy_blocks = nrow(busy),
                   busy_by_day = busy_days, problem = problems))
  })
  invisible(out)
}

# ---- The clock and the default calendar ----

# `a`, or `b` if `a` is NULL or empty
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# The current time; a function of its own so tests can fix the clock
current_time <- function() Sys.time()

# The calendars in the AVAILABILITY_CALENDAR environment variable, or NULL
default_calendar <- function() {
  x <- Sys.getenv("AVAILABILITY_CALENDAR")
  if (nzchar(x)) trimws(strsplit(x, ";")[[1]]) else NULL
}

# ---- Checking settings ----

# Stop unless `x`, from the argument called `name`, is a start and a later
# end, as "HH:MM"
check_time_range <- function(x, name, example) {
  x <- trimws(x)
  ok <- length(x) == 2 &&
    all(grepl("^(([01]?[0-9]|2[0-3]):[0-5][0-9]|24:00)$", x))
  if (ok) {
    minutes <- vapply(strsplit(x, ":", fixed = TRUE),
                      function(hm) sum(as.numeric(hm) * c(60, 1)), numeric(1))
    ok <- minutes[1] < minutes[2]
  }
  if (!ok) {
    stop("`", name, "` must give a start and a later end as 24-hour \"HH:MM\" ",
         "times, such as ", example, ".", call. = FALSE)
  }
}

# ---- Hiding secret links ----

# Shorten a calendar link so it can be shared without exposing the secret
# part. Any part of the path or query can be secret, so only the site and
# common file names are kept; for a file, only its name.
mask_link <- function(x) {
  if (!grepl("^[a-z][a-z0-9+.-]*://", x, ignore.case = TRUE)) {
    return(basename(sub("[?].*$", "", x)))
  }
  site <- sub("^([^:]+://)([^/?#]*@)?([^/?#]*).*$", "\\1\\3", x)
  file <- basename(sub("[?#].*$", "", x))
  known <- grepl("^(basic|calendar|reachcalendar)[.](ics|html)$", file,
                 ignore.case = TRUE)
  paste0(site, "/...", if (known) paste0("/", file))
}

# Shorten every link in a message from R, and the path or link `source`
mask_text <- function(text, source) {
  text <- gsub(source, mask_link(source), text, fixed = TRUE)
  links <- gregexpr("[A-Za-z][A-Za-z0-9+.-]*://[^[:space:]'\"]+", text)
  regmatches(text, links) <- lapply(
    regmatches(text, links),
    function(link) vapply(link, mask_link, "", USE.NAMES = FALSE))
  text
}

# ---- Free-time computation ---------------------------------------------------

# The open times on date `d` as a data frame of start and end times, after
# leaving out busy and protected times and slots that are too short
free_slots <- function(d, busy, work_hours, tz, min_minutes, buffer, notice,
                       round_to, protect, now) {
  s <- as.POSIXct(paste(d, work_hours[1]), tz = tz)
  e <- as.POSIXct(paste(d, work_hours[2]), tz = tz)
  s <- max(s, now + notice * 60)

  b <- busy[busy$end > s & busy$start < e, , drop = FALSE]
  b$start <- b$start - buffer * 60
  b$end <- b$end + buffer * 60
  for (p in protect) {
    hm <- strsplit(p, "-")[[1]]
    b <- rbind(b, data.frame(start = as.POSIXct(paste(d, hm[1]), tz = tz),
                             end = as.POSIXct(paste(d, hm[2]), tz = tz)))
  }
  b <- b[order(b$start), , drop = FALSE]

  out_s <- out_e <- .POSIXct(numeric(), tz = tz)
  cursor <- s
  for (i in seq_len(nrow(b))) {
    if (b$start[i] > cursor) {
      out_s <- c(out_s, cursor)
      out_e <- c(out_e, min(b$start[i], e))
    }
    cursor <- max(cursor, b$end[i])
    if (cursor >= e) break
  }
  if (cursor < e) {
    out_s <- c(out_s, cursor)
    out_e <- c(out_e, e)
  }

  step <- round_to * 60
  out_s <- .POSIXct(ceiling(as.numeric(out_s) / step) * step, tz = tz)
  out_e <- .POSIXct(floor(as.numeric(out_e) / step) * step, tz = tz)
  keep <- as.numeric(out_e - out_s, units = "mins") >= min_minutes
  data.frame(start = out_s[keep], end = out_e[keep])
}

# A date as text, such as "Friday, Oct 16"
format_day <- function(d) {
  lt <- as.POSIXlt(d)
  paste0(weekdays(d), ", ", month.abb[lt$mon + 1], " ", lt$mday)
}

# A pair of times as text, such as "1:00-2:30 pm" (with an en dash)
format_range <- function(a, b) {
  clock <- function(x) {
    lt <- as.POSIXlt(x)
    h <- (lt$hour - 1) %% 12 + 1
    list(time = sprintf("%d:%02d", h, lt$min),
         ampm = if (lt$hour < 12) "am" else "pm")
  }
  x <- clock(a)
  y <- clock(b)
  dash <- intToUtf8(8211) # en dash
  if (x$ampm == y$ampm) {
    paste0(x$time, dash, y$time, " ", y$ampm)
  } else {
    paste0(x$time, " ", x$ampm, dash, y$time, " ", y$ampm)
  }
}

# Name `tz` as it is called on `dates`. A zone without a year-round name can
# have two, if the clocks change between the dates.
default_tz_label <- function(tz, dates) {
  labels <- c("America/New_York" = "Eastern", "America/Chicago" = "Central",
              "America/Denver" = "Mountain", "America/Phoenix" = "Mountain (AZ)",
              "America/Los_Angeles" = "Pacific")
  if (tz %in% names(labels)) return(labels[[tz]])
  noon <- as.POSIXct(paste(dates, "12:00"), tz = tz)
  paste(unique(format(noon, "%Z")), collapse = "/")
}

# ---- ICS parsing -------------------------------------------------------------

# Read an .ics file or link into a list of events, each a list of its
# properties, and register the time zones it defines
read_ics <- function(source) {
  con <- if (grepl("^(https?|webcal)://", source)) {
    url(sub("^webcal://", "https://", source))
  } else {
    file(source)
  }
  on.exit(close(con))
  # Opening a bad URL or path warns (with the reason) and then errors
  reason <- NULL
  raw <- tryCatch(
    withCallingHandlers(
      readLines(con, warn = FALSE, encoding = "UTF-8"),
      warning = function(w) {
        reason <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) fail_read(source, reason %||% conditionMessage(e))
  )
  if (!any(raw == "BEGIN:VCALENDAR" | startsWith(raw, "BEGIN:VCALENDAR"))) {
    stop("This does not look like an .ics calendar:\n  ", mask_link(source),
         "\nIf it is a published Outlook link, use the ICS link, not the HTML one.",
         call. = FALSE)
  }

  # Unfold continuation lines (RFC 5545: lines starting with space/tab)
  cont <- grepl("^[ \t]", raw)
  grp <- cumsum(!cont)
  raw <- vapply(split(sub("^[ \t]", "", raw), grp), paste, "", collapse = "")
  raw <- sub("\r$", "", raw)
  n_lines <- length(raw)

  wanted <- "^(BEGIN|END|DTSTART|DTEND|DURATION|RRULE|EXDATE|RECURRENCE-ID|UID|STATUS|TRANSP|X-MICROSOFT-CDO-BUSYSTATUS|TZID|TZOFFSETTO)[;:]"
  raw <- raw[grepl(wanted, raw)]

  events <- list()
  cur <- NULL
  depth <- 0
  zones <- list()
  vtz <- NULL
  part <- NULL
  for (line in raw) {
    # Time-zone definitions: keep each zone's standard and daylight offsets
    if (line == "BEGIN:VTIMEZONE") {
      vtz <- list()
      next
    }
    if (!is.null(vtz)) {
      if (line == "END:VTIMEZONE") {
        if (!is.null(vtz$tzid)) zones[[vtz$tzid]] <- vtz
        vtz <- NULL
      } else if (line %in% c("BEGIN:STANDARD", "BEGIN:DAYLIGHT")) {
        part <- tolower(sub("BEGIN:", "", line))
      } else if (startsWith(line, "TZID")) {
        vtz$tzid <- gsub('"', "", parse_prop(line)$value)
      } else if (startsWith(line, "TZOFFSETTO") && !is.null(part)) {
        vtz[[part]] <- parse_offset(parse_prop(line)$value)
      }
      next
    }
    if (line == "BEGIN:VEVENT") {
      cur <- list(exdate = list())
      depth <- 1
      next
    }
    if (is.null(cur)) next
    if (startsWith(line, "BEGIN:")) { depth <- depth + 1; next }  # e.g. VALARM
    if (line == "END:VEVENT") {
      events[[length(events) + 1]] <- cur
      cur <- NULL
      next
    }
    if (startsWith(line, "END:")) { depth <- depth - 1; next }
    if (depth > 1) next
    p <- parse_prop(line)
    if (p$name == "EXDATE") {
      cur$exdate[[length(cur$exdate) + 1]] <- p
    } else {
      cur[[p$name]] <- p
    }
  }
  register_zones(zones)
  attr(events, "n_lines") <- n_lines
  events
}

# Stop because a calendar could not be read, without showing its full link
fail_read <- function(source, reason) {
  hint <- if (grepl("...", source, fixed = TRUE)) {
    "The link contains '...', so it looks like a placeholder. "
  } else {
    ""
  }
  stop("Could not read the calendar:\n  ", mask_link(source),
       "\nReason: ", mask_text(reason, source), "\n", hint,
       "Check that it is the full .ics link (or an existing file path).",
       call. = FALSE)
}

# Split a line of an .ics file into its name, parameters, and value
parse_prop <- function(line) {
  m <- regmatches(line, regexec(
    '^([A-Z-]+)((?:;[A-Za-z-]+=(?:"[^"]*"|[^;:]*))*):(.*)$', line, perl = TRUE))[[1]]
  params <- list()
  if (nzchar(m[3])) {
    kv <- regmatches(m[3], gregexpr('[A-Za-z-]+=(?:"[^"]*"|[^;:]*)', m[3], perl = TRUE))[[1]]
    for (x in kv) {
      k <- sub("=.*", "", x)
      params[[toupper(k)]] <- gsub('"', "", sub("^[^=]*=", "", x))
    }
  }
  list(name = m[2], params = params, value = m[4])
}

# Time zones learned from calendars' own VTIMEZONE definitions, and unknown
# zones already warned about (so each is reported once per session)
tz_cache <- new.env(parent = emptyenv())
tz_warned <- new.env(parent = emptyenv())

# Map a TZID (Olson or Windows-style) to an Olson name R understands
resolve_tz <- function(tzid, fallback, warn = TRUE) {
  if (is.null(tzid)) return(fallback)
  by_name <- tz_by_name(tzid)
  if (!is.null(by_name)) return(by_name)
  if (exists(tzid, envir = tz_cache, inherits = FALSE)) {
    return(get(tzid, envir = tz_cache))
  }
  if (warn && !exists(tzid, envir = tz_warned, inherits = FALSE)) {
    assign(tzid, TRUE, envir = tz_warned)
    warning("Unknown time zone '", tzid, "'; assuming ", fallback, call. = FALSE)
  }
  fallback
}

# OlsonNames() reads the time-zone database from disk on every call, which is
# slow on Windows, so each name's answer is remembered
tz_name_memo <- new.env(parent = emptyenv())

# Look up a time zone by name, remembering the answer because it is slow
tz_by_name <- function(tzid) {
  if (!exists(tzid, envir = tz_name_memo, inherits = FALSE)) {
    assign(tzid, list(tz_by_name_lookup(tzid)), envir = tz_name_memo)
  }
  get(tzid, envir = tz_name_memo)[[1]]
}

# The Olson name for an Olson or Windows time-zone name, or NULL
tz_by_name_lookup <- function(tzid) {
  if (tzid %in% OlsonNames()) return(tzid)
  win <- c(
    "Eastern" = "America/New_York", "Central" = "America/Chicago",
    "Canada Central" = "America/Regina", "US Mountain" = "America/Phoenix",
    "Mountain" = "America/Denver", "Alberta" = "America/Edmonton",
    "Pacific" = "America/Los_Angeles", "Alaska" = "America/Anchorage",
    "Hawaii" = "Pacific/Honolulu", "Atlantic" = "America/Halifax",
    "Newfoundland" = "America/St_Johns", "SA Pacific" = "America/Bogota",
    "GMT Standard" = "Europe/London", "Greenwich" = "UTC",
    "W. Europe" = "Europe/Berlin", "Romance" = "Europe/Paris",
    "Central Europe" = "Europe/Budapest", "E. Europe" = "Europe/Bucharest",
    "India" = "Asia/Kolkata", "China" = "Asia/Shanghai",
    "Tokyo" = "Asia/Tokyo", "Korea" = "Asia/Seoul",
    "AUS Eastern" = "Australia/Sydney", "UTC" = "UTC"
  )
  # Longest key first so "US Mountain" beats "Mountain", etc.
  for (k in names(win)[order(-nchar(names(win)))]) {
    if (grepl(k, tzid, fixed = TRUE)) return(win[[k]])
  }
  NULL
}

# "-0700" -> -7, "+0530" -> 5.5
parse_offset <- function(x) {
  x <- trimws(x)
  sign <- if (startsWith(x, "-")) -1 else 1
  digits <- sub("^[+-]", "", x)
  sign * (as.numeric(substr(digits, 1, 2)) + as.numeric(substr(digits, 3, 4)) / 60)
}

# For zones whose names R does not recognize, pick a zone with the same
# standard offset and daylight-saving behavior as the calendar's definition
register_zones <- function(zones) {
  typical <- c(
    "-10 FALSE" = "Pacific/Honolulu", "-9 TRUE" = "America/Anchorage",
    "-8 TRUE" = "America/Los_Angeles", "-7 TRUE" = "America/Denver",
    "-7 FALSE" = "America/Phoenix", "-6 TRUE" = "America/Chicago",
    "-6 FALSE" = "America/Regina", "-5 TRUE" = "America/New_York",
    "-5 FALSE" = "America/Bogota", "-4 TRUE" = "America/Halifax",
    "-4 FALSE" = "America/Puerto_Rico", "-3.5 TRUE" = "America/St_Johns",
    "0 TRUE" = "Europe/London", "0 FALSE" = "UTC",
    "1 TRUE" = "Europe/Paris", "1 FALSE" = "Africa/Lagos",
    "2 TRUE" = "Europe/Helsinki", "2 FALSE" = "Africa/Johannesburg",
    "3 FALSE" = "Europe/Moscow", "5.5 FALSE" = "Asia/Kolkata",
    "8 FALSE" = "Asia/Shanghai", "9 FALSE" = "Asia/Tokyo",
    "10 TRUE" = "Australia/Sydney", "10 FALSE" = "Australia/Brisbane",
    "12 TRUE" = "Pacific/Auckland"
  )
  for (z in zones) {
    if (is.null(z$standard) || !is.null(tz_by_name(z$tzid))) next
    dst <- !is.null(z$daylight) && z$daylight != z$standard
    olson <- typical[paste(z$standard, dst)]
    if (is.na(olson) && !dst && z$standard == round(z$standard)) {
      olson <- sprintf("Etc/GMT%+d", -z$standard)  # Etc signs are reversed
    }
    if (!is.na(olson)) assign(z$tzid, unname(olson), envir = tz_cache)
  }
}

# Returns list(time = POSIXct, tz = zone to expand recurrences in, allday)
parse_ics_time <- function(p, user_tz) {
  v <- trimws(strsplit(p$value, ",")[[1]])
  if (all(grepl("^\\d{8}$", v)) || identical(p$params$VALUE, "DATE")) {
    t <- as.POSIXct(format(as.Date(substr(v, 1, 8), "%Y%m%d")), tz = user_tz)
    return(list(time = t, tz = user_tz, allday = TRUE))
  }
  utc <- endsWith(v, "Z")
  tz <- if (any(utc)) "UTC" else resolve_tz(p$params$TZID, user_tz)
  t <- as.POSIXct(sub("Z$", "", v), format = "%Y%m%dT%H%M%S", tz = tz)
  # Expand UTC-anchored recurrences in the user's local wall time
  list(time = t, tz = if (tz == "UTC") user_tz else tz, allday = FALSE)
}

# An .ics duration in seconds: "PT1H30M" -> 5400
parse_duration <- function(x) {
  sign <- if (startsWith(x, "-")) -1 else 1
  grab <- function(unit) {
    m <- regmatches(x, regexpr(paste0("\\d+", unit), x))
    if (length(m)) as.numeric(sub(unit, "", m)) else 0
  }
  sign * (grab("W") * 604800 + grab("D") * 86400 +
            grab("H") * 3600 + grab("M") * 60 + grab("S"))
}

# ---- Busy intervals (with recurrence expansion) ------------------------------

# "busy", "tentative", "free", or "cancelled"
event_status <- function(e) {
  status <- toupper(e$STATUS$value %||% "")
  transp <- toupper(e$TRANSP$value %||% "OPAQUE")
  ms <- toupper(e[["X-MICROSOFT-CDO-BUSYSTATUS"]]$value %||% "BUSY")
  if (status == "CANCELLED") return("cancelled")
  if (transp == "TRANSPARENT" || ms %in% c("FREE", "WORKINGELSEWHERE")) {
    return("free")
  }
  if (ms == "TENTATIVE" || status == "TENTATIVE") return("tentative")
  "busy"
}

# The busy times between `win_start` and `win_end` as a data frame of start
# and end times, one row for each occurrence of each event
busy_times <- function(events, win_start, win_end, tz, tentative_busy) {
  empty <- data.frame(start = .POSIXct(numeric(), tz = tz),
                      end = .POSIXct(numeric(), tz = tz))
  events <- Filter(function(e) !is.null(e$DTSTART), events)
  if (length(events) == 0) return(empty)

  is_busy <- function(e) {
    switch(event_status(e), busy = TRUE, tentative = tentative_busy, FALSE)
  }

  # Overrides of single occurrences of a recurring series
  overrides <- Filter(function(e) !is.null(e[["RECURRENCE-ID"]]), events)
  override_ids <- lapply(overrides, function(e) {
    list(uid = e$UID$value %||% "",
         time = parse_ics_time(e[["RECURRENCE-ID"]], tz)$time)
  })

  # Cheap date checks on the raw text, to skip events that cannot touch the
  # window before doing slow time-zone conversions. A day of slack on each
  # side covers time-zone differences.
  first_day <- as.Date(format(win_start, "%Y-%m-%d", tz = tz)) - 1
  last_day <- as.Date(format(win_end, "%Y-%m-%d", tz = tz)) + 1
  raw_day <- function(x) as.Date(substr(x, 1, 8), "%Y%m%d")
  outside_window <- function(e) {
    if ((raw_day(e$DTSTART$value) > last_day) %in% TRUE) return(TRUE)
    if (!is.null(e$RRULE)) {
      until <- regmatches(e$RRULE$value,
                          regexpr("(?<=UNTIL=)[0-9]{8}", e$RRULE$value, perl = TRUE))
      return(length(until) == 1 && raw_day(until) < first_day)
    }
    !is.null(e$DTEND) && (raw_day(e$DTEND$value) < first_day) %in% TRUE
  }

  event_rows <- function(e) {
    if (outside_window(e)) return(NULL)
    st <- parse_ics_time(e$DTSTART, tz)
    if (is.na(st$time[1])) stop("unreadable start time '", e$DTSTART$value, "'")
    dur <- if (!is.null(e$DTEND)) {
      as.numeric(parse_ics_time(e$DTEND, tz)$time[1]) - as.numeric(st$time[1])
    } else if (!is.null(e$DURATION)) {
      parse_duration(e$DURATION$value)
    } else if (st$allday) 86400 else 0

    starts <- st$time[1]
    if (!is.null(e$RRULE) && is.null(e[["RECURRENCE-ID"]])) {
      starts <- expand_rrule(st, e$RRULE$value, win_end, tz, win_start)
      ex <- do.call(c, lapply(e$exdate, function(p) parse_ics_time(p, tz)$time))
      uid <- e$UID$value %||% ""
      for (o in override_ids) if (o$uid == uid) ex <- c(ex, o$time)
      if (length(ex)) {
        drop <- vapply(as.numeric(starts),
                       function(s) any(abs(s - as.numeric(ex)) < 60), TRUE)
        starts <- starts[!drop]
      }
    }
    if (!is_busy(e) || is.na(dur) || dur <= 0) return(NULL)
    starts <- .POSIXct(as.numeric(starts), tz = tz)
    ends <- starts + dur
    keep <- ends > win_start & starts < win_end
    if (!any(keep)) return(NULL)
    data.frame(start = starts[keep], end = ends[keep])
  }

  # One unusual event should not stop the whole calendar from being read
  problems <- character()
  rows <- lapply(events, function(e) {
    tryCatch(event_rows(e), error = function(err) {
      problems <<- c(problems, conditionMessage(err))
      NULL
    })
  })
  if (length(problems)) {
    warning(length(problems), " calendar event(s) could not be read and ",
            "were treated as free time. First problem: ", problems[1],
            call. = FALSE)
  }
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(empty)
  out <- do.call(rbind, rows)
  attr(out$start, "tzone") <- tz
  attr(out$end, "tzone") <- tz
  out
}

# The start times of a recurring event, from its first start and its RRULE
expand_rrule <- function(st, rrule, win_end, user_tz, win_start = NULL) {
  parts <- strsplit(strsplit(rrule, ";")[[1]], "=")
  rr <- stats::setNames(lapply(parts, `[`, 2), vapply(parts, `[`, "", 1))

  ev_tz <- st$tz
  lt <- as.POSIXlt(st$time[1], tz = ev_tz)
  d0 <- as.Date(format(lt, "%Y-%m-%d"))
  tod <- format(lt, "%H:%M:%S")
  d_end <- as.Date(format(win_end, "%Y-%m-%d", tz = ev_tz)) + 1

  dates <- rrule_dates(rr, d0, d_end)
  if (!is.null(rr$COUNT)) dates <- utils::head(dates, as.integer(rr$COUNT))
  # Converting dates to times is slow, so drop occurrences well before the
  # window first (a week of slack covers multi-day events)
  if (!is.null(win_start)) {
    dates <- dates[dates >= as.Date(format(win_start, "%Y-%m-%d", tz = ev_tz)) - 7]
  }
  # A series that starts after the window has no dates to expand
  if (length(dates) == 0) return(.POSIXct(numeric(), tz = user_tz))
  starts <- as.POSIXct(paste(dates, tod), format = "%Y-%m-%d %H:%M:%S",
                       tz = ev_tz)

  if (!is.null(rr$UNTIL)) {
    until <- parse_ics_time(list(value = rr$UNTIL, params = list()), ev_tz)$time
    if (grepl("^\\d{8}$", rr$UNTIL)) until <- until + 86399
    # Compare as numbers: UNTIL is often in UTC while starts are local
    starts <- starts[as.numeric(starts) <= as.numeric(until)]
  }
  attr(starts, "tzone") <- user_tz
  starts
}

# The dates on which a parsed RRULE repeats, from `d0` to `d_end`, without
# applying COUNT or the time in UNTIL
rrule_dates <- function(rr, d0, d_end) {
  wday <- function(d) as.POSIXlt(d)$wday            # 0 = Sunday
  codes <- c(SU = 0, MO = 1, TU = 2, WE = 3, TH = 4, FR = 5, SA = 6)
  interval <- as.integer(rr$INTERVAL %||% 1)
  byday <- if (!is.null(rr$BYDAY)) strsplit(rr$BYDAY, ",")[[1]] else NULL
  by_wd <- codes[sub("^[+-]?\\d*", "", byday)]
  by_ord <- suppressWarnings(as.integer(sub("[A-Z]+$", "", byday)))
  bymonthday <- if (!is.null(rr$BYMONTHDAY)) as.integer(strsplit(rr$BYMONTHDAY, ",")[[1]])
  bymonth <- if (!is.null(rr$BYMONTH)) as.integer(strsplit(rr$BYMONTH, ",")[[1]])
  setpos <- if (!is.null(rr$BYSETPOS)) as.integer(rr$BYSETPOS)
  if (d_end < d0) return(as.Date(character()))

  # All qualifying days within one month starting at `m`
  month_days <- function(m) {
    last <- seq(m, by = "month", length.out = 2)[2] - 1
    dm <- seq(m, last, by = "day")
    cand <- if (!is.null(bymonthday)) {
      idx <- ifelse(bymonthday > 0, bymonthday, length(dm) + bymonthday + 1)
      dm[idx[idx >= 1 & idx <= length(dm)]]
    } else if (!is.null(byday)) {
      do.call(c, lapply(seq_along(byday), function(i) {
        hits <- dm[wday(dm) == by_wd[i]]
        o <- by_ord[i]
        if (is.na(o)) hits else if (o > 0) hits[o] else rev(hits)[-o]
      }))
    } else {
      dm[as.POSIXlt(d0)$mday[as.POSIXlt(d0)$mday <= length(dm)]]
    }
    cand <- sort(unique(cand[!is.na(cand)]))
    if (!is.null(setpos) && length(cand)) {
      cand <- if (setpos > 0) cand[setpos] else rev(cand)[-setpos]
    }
    cand
  }
  first_of <- function(d) as.Date(format(d, "%Y-%m-01"))

  dates <- switch(rr$FREQ,
    DAILY = {
      d <- seq(d0, d_end, by = interval)
      if (!is.null(byday)) d <- d[wday(d) %in% by_wd]
      d
    },
    WEEKLY = {
      monday <- d0 - (wday(d0) + 6) %% 7
      weeks <- seq(monday, d_end, by = 7 * interval)
      offs <- if (!is.null(byday)) (by_wd + 6) %% 7 else (wday(d0) + 6) %% 7
      as.Date(as.vector(outer(as.numeric(weeks), offs, "+")), origin = "1970-01-01")
    },
    MONTHLY = {
      months <- seq(first_of(d0), d_end, by = paste(interval, "months"))
      do.call(c, lapply(months, month_days))
    },
    YEARLY = {
      mons <- bymonth %||% (as.POSIXlt(d0)$mon + 1)
      years <- seq(as.POSIXlt(d0)$year + 1900, as.POSIXlt(d_end)$year + 1900,
                   by = interval)
      if (is.null(byday) && is.null(bymonthday)) bymonthday <- as.POSIXlt(d0)$mday
      do.call(c, lapply(years, function(y) {
        do.call(c, lapply(mons, function(mo) {
          month_days(as.Date(sprintf("%d-%02d-01", y, mo)))
        }))
      }))
    },
    as.Date(character())
  )
  dates <- sort(unique(dates))
  dates[dates >= d0 & dates <= d_end]
}
