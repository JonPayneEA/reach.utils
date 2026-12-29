#' Coerce a vector to UTC POSIXct
#'
#' Converts character strings or existing POSIXct objects to POSIXct with
#' UTC timezone, which is the standard used across the flode ecosystem.
#'
#' @param x A character vector, POSIXct, or POSIXlt object.
#' @param fmt Optional format string passed to [base::strptime()]. If `NULL`,
#'   [lubridate::as_datetime()] is used for automatic parsing.
#'
#' @return A POSIXct vector in UTC.
#' @export
#'
#' @examples
#' as_utc("2024-01-15 06:00:00")
#' as_utc("15/01/2024 06:00", fmt = "%d/%m/%Y %H:%M")
as_utc <- function(x, fmt = NULL) {
  if (!is.null(fmt)) {
    parsed <- as.POSIXct(strptime(x, format = fmt, tz = "UTC"))
  } else {
    parsed <- lubridate::as_datetime(x, tz = "UTC")
  }
  if (all(is.na(parsed)) && length(x) > 0) {
    cli::cli_warn("as_utc: all values failed to parse. Check your format string.")
  }
  parsed
}

#' Parse datetimes using common EA formats
#'
#' Attempts to parse datetime strings using a prioritised list of formats
#' commonly encountered in Environment Agency hydrometric data, falling back
#' gracefully if a format does not match.
#'
#' A two-digit year is read as 1969 to 2068. A time with an offset from UTC, such as
#' `2024-07-01T10:00:00+01:00`, is turned into UTC. A time marked am or pm is not read.
#'
#' @param x A character vector of datetime strings.
#'
#' @return A POSIXct vector in UTC. Values that could not be parsed are `NA`.
#' @export
#'
#' @examples
#' parse_datetime("2024-01-15T06:00:00Z")
#' parse_datetime("15/01/2024 06:00")
parse_datetime <- function(x) {
  ea_formats <- c(
    "%Y-%m-%dT%H:%M:%SZ",
    "%Y-%m-%dT%H:%M:%S",
    "%Y-%m-%d %H:%M:%S",
    "%Y-%m-%d %H:%M",
    "%d/%m/%Y %H:%M:%S",
    "%d/%m/%Y %H:%M",
    "%d/%m/%Y",
    "%Y-%m-%d",
    "%d/%m/%y %H:%M:%S",
    "%d/%m/%y %H:%M",
    "%d/%m/%y"
  )
  stamp <- .split_offset(x)

  result <- rep(as.POSIXct(NA, tz = "UTC"), length(x))

  for (fmt in ea_formats) {
    missing_idx <- which(is.na(result))
    if (length(missing_idx) == 0L) break
    attempt <- .read_stamps(stamp$text[missing_idx], fmt, "UTC")
    parsed_idx <- which(!is.na(attempt))
    result[missing_idx[parsed_idx]] <- attempt[parsed_idx]
  }
  result <- result - stamp$offset

  n_fail <- sum(is.na(result))
  if (n_fail > 0) {
    cli::cli_warn(
      "{n_fail} value{?s} could not be parsed and {?was/were} set to NA."
    )
  }
  result
}

# Times read in one format. strptime() ignores what is left over, so it would take 01/02/20 for the
# year 20, and drop a "pm": those are missing instead.
.read_stamps <- function(text, format, tz) {
  t <- as.POSIXct(text, format = format, tz = tz)
  year <- as.POSIXlt(t)$year + 1900
  t[which(year < 1000)] <- NA
  t[grepl("[0-9]\\s*[ap]\\.?m\\.?$", text, ignore.case = TRUE)] <- NA
  t
}

# Stamps without their offset from UTC, and the offset of each in seconds: 0 where there is none.
.split_offset <- function(x) {
  x <- as.character(x)
  pattern <- "(:[0-9]{2}(\\.[0-9]+)?)\\s?([+-])([0-9]{2}):?([0-9]{2})$"
  has <- grepl(pattern, x)
  offset <- numeric(length(x))
  if (any(has)) {
    part <- function(i) sub(paste0("^.*", pattern), paste0("\\", i), x[has])
    offset[has] <- ifelse(part(3) == "-", -1, 1) *
      (3600 * as.numeric(part(4)) + 60 * as.numeric(part(5)))
    x[has] <- sub(pattern, "\\1", x[has])
  }
  list(text = x, offset = offset, has = has)
}

#' Floor a datetime vector to a given time unit
#'
#' A thin wrapper around [lubridate::floor_date()] using the same interface
#' as the rest of the reach.utils datetime helpers.
#'
#' @param x A POSIXct vector.
#' @param unit A string accepted by [lubridate::floor_date()], such as
#'   `"15 minutes"`, `"1 hour"`, `"day"`.
#'
#' @return A POSIXct vector floored to `unit`.
#' @export
#'
#' @examples
#' x <- as_utc("2024-01-15 06:37:22")
#' floor_to(x, "15 minutes")
#' floor_to(x, "1 hour")
floor_to <- function(x, unit) {
  lubridate::floor_date(x, unit = unit)
}

#' Generate a regular datetime sequence
#'
#' Creates a sequence of POSIXct datetimes from `from` to `to` at the
#' specified interval.
#'
#' @param from Start datetime (POSIXct or character coercible via [as_utc()]).
#' @param to End datetime (POSIXct or character coercible via [as_utc()]).
#' @param by Interval string, e.g. `"15 mins"`, `"1 hour"`, `"1 day"`.
#'
#' @return A POSIXct vector in UTC.
#' @export
#'
#' @examples
#' seq_datetime("2024-01-01", "2024-01-02", by = "1 hour")
seq_datetime <- function(from, to, by) {
  if (!inherits(from, "POSIXct")) from <- as_utc(from)
  if (!inherits(to,   "POSIXct")) to   <- as_utc(to)
  seq(from, to, by = by)
}

#' Find the water year of a datetime
#'
#' Returns the water year each datetime falls in, as the year in which it
#' begins: `2023-10-01` is in water year 2023. This is UK practice. The US
#' Geological Survey names a water year by the year in which it ends, so check
#' which is meant before joining to data from elsewhere. Use
#' [water_year_label()] wherever a person will read the year.
#'
#' A water year starts at 09:00 GMT, as the hydrometric day does, so 08:45 on
#' 1 October is still in the old one. Calendar years start at midnight.
#'
#' A date with no time stands for the day that starts at 09:00 on it, so
#' 1 October is in the new water year. Daily values are often stamped at
#' midnight instead: give `daily = TRUE` for those, or use
#' [record_water_year()], which tells them apart.
#'
#' @param x A POSIXct or Date vector, or a character vector: dates such as
#'   `"2024-10-01"`, or date-times coercible via [as_utc()].
#' @param start_month The month the year starts in, 1 to 12. Default `10`, for
#'   October; `1` gives calendar years.
#' @param daily `TRUE` where each time in `x` stands for its whole day.
#'
#' @return An integer vector of water years, `NA` where `x` is missing.
#' @seealso [record_water_year()], [water_year_label()], [water_year_bounds()]
#' @export
#'
#' @examples
#' water_year(as_utc(c("2024-10-01 08:45:00", "2024-10-01 09:00:00")))
#' # [1] 2023 2024
#' water_year(as.Date("2024-10-01"))
#' # [1] 2024
water_year <- function(x, start_month = 10L, daily = FALSE) {
  if (!(is.numeric(start_month) && length(start_month) == 1L && start_month %in% 1:12)) {
    cli::cli_abort("{.arg start_month} must be a month from 1 to 12.")
  }
  if (!isTRUE(daily) && !isFALSE(daily)) {
    cli::cli_abort("{.arg daily} must be TRUE or FALSE.")
  }
  whole_day <- if (is.character(x)) {
    grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
  } else {
    inherits(x, "Date")
  }
  if (!inherits(x, "POSIXct")) x <- as_utc(x)
  if (start_month != 1) x <- x - ifelse(daily | whole_day, 0, 9 * 3600)
  yr  <- as.integer(format(x, "%Y", tz = "UTC"))
  # The first nine hours of the starting month fall in the month before, once moved back.
  mon <- as.integer(format(x, "%m", tz = "UTC"))
  yr - as.integer(mon < start_month)
}

#' Find the water year of each step of a record
#'
#' [water_year()] for a whole series, for working out annual figures. It adds two
#' things that need the whole series to be seen:
#'
#' * Daily values stamped at midnight each count in the year of their date.
#' * A record that starts between midnight and 09:00 on the first day of a water
#'   year opens with a few hours of the year before. They are `NA`, so that they
#'   are not taken for a year with its own total or maximum.
#'
#' @param time A POSIXct or Date vector, or a character vector as [water_year()]
#'   takes: the times of the record's steps.
#' @inheritParams water_year
#'
#' @return An integer vector as long as `time`, `NA` for the opening hours above
#'   and where `time` is missing.
#' @seealso [water_year()]
#' @export
#'
#' @examples
#' hourly <- seq_datetime("2023-10-01 00:00:00", "2023-10-02 00:00:00", by = "1 hour")
#' record_water_year(hourly)   # nine NA, then 2023
#' daily <- seq_datetime("2023-09-30", "2023-10-02", by = "1 day")
#' record_water_year(daily)    # 2022 2023 2023
record_water_year <- function(time, start_month = 10L) {
  if (inherits(time, "Date")) return(water_year(time, start_month))
  if (is.character(time) && !any(grepl(":", time, fixed = TRUE))) {
    return(water_year(time, start_month))
  }
  if (!inherits(time, "POSIXct")) time <- as_utc(time)
  secs <- sort(unique(as.numeric(time)))
  if (length(secs) < 2L) return(water_year(time, start_month))
  if (all(secs %% 86400 == 0)) return(water_year(time, start_month, daily = TRUE))
  year <- water_year(time, start_month)
  first <- as.POSIXct(secs[1L], origin = "1970-01-01", tz = "UTC")
  # Only for a series of steps: a list of flood peaks keeps its first year.
  if (stats::median(diff(secs)) < 86400 &&
        water_year(first, start_month) != water_year(first, start_month, daily = TRUE)) {
    year[which(year == water_year(first, start_month))] <- NA_integer_
  }
  year
}

#' Write a water year with both its years
#'
#' Turns the starting years that [water_year()] gives into labels such as
#' `"2023/24"`, which cannot be mistaken for the year before or after.
#'
#' @param year Whole numbers: the years in which the water years begin.
#' @param sep The mark between the two years. Default `"/"`; use `"-"` in file
#'   names, which cannot hold a slash.
#'
#' @return A character vector, `NA` where `year` is missing.
#' @seealso [water_year()]
#' @export
#'
#' @examples
#' water_year_label(2023)
#' # [1] "2023/24"
#' water_year_label(water_year(as_utc("2024-02-10")), sep = "-")
#' # [1] "2023-24"
water_year_label <- function(year, sep = "/") {
  if (!is.numeric(year) || any(year != floor(year), na.rm = TRUE)) {
    cli::cli_abort("{.arg year} must be whole numbers, as {.fn water_year} gives.")
  }
  out <- sprintf("%d%s%02d", as.integer(year), sep, as.integer((year + 1) %% 100))
  out[is.na(year)] <- NA_character_
  out
}

#' Detect gaps in a regular datetime sequence
#'
#' Checks a POSIXct vector for intervals larger than the expected `by` step
#' and returns a data frame describing each gap found. Useful for QA of
#' sensor or telemetry data before processing.
#'
#' @param x A POSIXct vector, expected to be in ascending order.
#' @param by Expected interval as a string accepted by [base::seq.POSIXt()],
#'   e.g. `"15 mins"`, `"1 hour"`, `"1 day"`.
#'
#' @return A data frame with columns:
#'   \describe{
#'     \item{`gap_start`}{POSIXct - the last timestamp before the gap.}
#'     \item{`gap_end`}{POSIXct - the first timestamp after the gap.}
#'     \item{`n_missing`}{integer - number of expected timestamps absent.}
#'   }
#'   Returns zero rows if no gaps are detected.
#' @export
#'
#' @examples
#' x <- as_utc(c("2024-01-01 00:00:00", "2024-01-01 00:15:00",
#'               "2024-01-01 01:00:00", "2024-01-01 01:15:00"))
#' detect_gaps(x, "15 mins")
detect_gaps <- function(x, by) {
  if (!inherits(x, "POSIXct")) x <- as_utc(x)
  x <- sort(x)

  empty <- data.frame(
    gap_start = as.POSIXct(character(), tz = "UTC"),
    gap_end   = as.POSIXct(character(), tz = "UTC"),
    n_missing = integer()
  )

  if (length(x) < 2L) return(empty)

  ref_seq       <- seq(x[1], x[1] + 2 * 86400, by = by)
  expected_secs <- as.numeric(difftime(ref_seq[2], ref_seq[1], units = "secs"))
  actual_secs   <- as.numeric(difftime(x[-1L], x[-length(x)], units = "secs"))

  gap_idx <- which(actual_secs > expected_secs + .Machine$double.eps)
  if (length(gap_idx) == 0L) return(empty)

  data.frame(
    gap_start = x[gap_idx],
    gap_end   = x[gap_idx + 1L],
    n_missing = as.integer(round(actual_secs[gap_idx] / expected_secs)) - 1L
  )
}

#' Format a duration as a human-readable string
#'
#' Converts a numeric duration in seconds to a concise string such as
#' `"2h 14m 30s"`. Sub-second durations are shown with two decimal places.
#' Primarily useful for logging pipeline runtimes via [log_timed()].
#'
#' @param seconds A non-negative numeric value representing a duration in
#'   seconds.
#'
#' @return A character string.
#' @export
#'
#' @examples
#' format_duration(8070)   # "2h 14m 30s"
#' format_duration(90)     # "1m 30s"
#' format_duration(0.4)    # "0.40s"
format_duration <- function(seconds) {
  if (seconds < 1) return(sprintf("%.2fs", seconds))
  s_int <- as.integer(round(seconds))
  h <- s_int %/% 3600L
  m <- (s_int %% 3600L) %/% 60L
  s <- s_int %% 60L
  if (h > 0L) {
    sprintf("%dh %dm %ds", h, m, s)
  } else if (m > 0L) {
    sprintf("%dm %ds", m, s)
  } else {
    sprintf("%ds", s)
  }
}

#' Check whether a datetime vector forms a complete regular series
#'
#' Returns `TRUE` if `x` contains every expected timestamp between `from` and
#' `to` at interval `by`, and `FALSE` otherwise. A natural companion to
#' [detect_gaps()] for use in pipeline assertions.
#'
#' @param x A POSIXct vector (or character coercible via [as_utc()]).
#' @param from Expected start datetime (POSIXct or character).
#' @param to Expected end datetime (POSIXct or character).
#' @param by Expected interval string, e.g. `"15 mins"`, `"1 hour"`.
#'
#' @return A single logical value.
#' @export
#'
#' @examples
#' x <- as_utc(c("2024-01-01 00:00:00", "2024-01-01 00:15:00", "2024-01-01 00:30:00"))
#' is_complete_series(x, "2024-01-01 00:00:00", "2024-01-01 00:30:00", "15 mins")
#' # [1] TRUE
is_complete_series <- function(x, from, to, by) {
  if (!inherits(x,    "POSIXct")) x    <- as_utc(x)
  if (!inherits(from, "POSIXct")) from <- as_utc(from)
  if (!inherits(to,   "POSIXct")) to   <- as_utc(to)
  expected <- seq(from, to, by = by)
  # Round to whole seconds before comparing to avoid floating-point mismatches
  x_s <- round(as.numeric(x))
  e_s <- round(as.numeric(expected))
  all(e_s %in% x_s)
}

#' Snap a datetime vector to the nearest grid point
#'
#' Rounds each element of `x` to the nearest multiple of `unit`, completing
#' the floor/round/ceiling trio alongside [floor_to()]. A thin wrapper around
#' [lubridate::round_date()].
#'
#' @param x A POSIXct vector.
#' @param unit A string accepted by [lubridate::round_date()], such as
#'   `"15 minutes"`, `"1 hour"`, `"day"`.
#'
#' @return A POSIXct vector rounded to the nearest `unit`.
#' @export
#'
#' @examples
#' x <- as_utc("2024-01-15 06:37:22")
#' snap_to_datetime(x, "15 minutes")  # rounds to 06:30
#' snap_to_datetime(x, "1 hour")      # rounds to 07:00
snap_to_datetime <- function(x, unit) {
  lubridate::round_date(x, unit = unit)
}
