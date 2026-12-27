test_that("as_utc parses ISO 8601 strings to UTC POSIXct", {
  x <- as_utc("2024-01-15 06:00:00")
  expect_s3_class(x, "POSIXct")
  expect_equal(attr(x, "tzone"), "UTC")
})

test_that("as_utc accepts a custom format string", {
  x <- as_utc("15/01/2024 06:00", fmt = "%d/%m/%Y %H:%M")
  expect_s3_class(x, "POSIXct")
  expect_equal(format(x, "%Y-%m-%d %H:%M", tz = "UTC"), "2024-01-15 06:00")
})

test_that("parse_datetime handles multiple EA formats", {
  formats <- c(
    "2024-01-15T06:00:00Z",
    "2024-01-15 06:00:00",
    "15/01/2024 06:00",
    "2024-01-15"
  )
  result <- parse_datetime(formats)
  expect_s3_class(result, "POSIXct")
  expect_equal(sum(is.na(result)), 0L)
})

test_that("floor_to floors datetime to 15 minutes", {
  x   <- as_utc("2024-01-15 06:37:22")
  out <- floor_to(x, "15 minutes")
  expect_equal(format(out, "%H:%M", tz = "UTC"), "06:30")
})

test_that("seq_datetime generates correct length sequence", {
  s <- seq_datetime("2024-01-01", "2024-01-01 02:00:00", by = "1 hour")
  expect_length(s, 3L)
  expect_s3_class(s, "POSIXct")
})

test_that("water_year labels October onwards as the current year", {
  x <- as_utc(c("2024-10-01 09:00:00", "2025-09-30 00:00:00"))
  expect_equal(water_year(x), c(2024L, 2024L))
})

test_that("water_year labels pre-October as the previous year", {
  x <- as_utc("2024-09-30")
  expect_equal(water_year(x), 2023L)
})

test_that("water_year keeps missing times missing and an empty vector empty", {
  expect_identical(water_year(as_utc(c("2024-10-02", NA))), c(2024L, NA))
  expect_identical(water_year(as.POSIXct(character(0), tz = "UTC")), integer(0))
})

test_that("water_year goes by the UTC clock, whatever the time zone of x", {
  # 09:30 on 1 October in British Summer Time is 08:30 in UTC.
  x <- as.POSIXct("2024-10-01 09:30:00", tz = "Europe/London")
  expect_identical(water_year(x), 2023L)
})

# Guards: the first nine hours of 1 October, and dates, put in the wrong year
test_that("a water year starts at 09:00 GMT, and a calendar year at midnight", {
  x <- as_utc(c("2024-10-01 00:00:00", "2024-10-01 08:59:59", "2024-10-01 09:00:00"))
  expect_identical(water_year(x), c(2023L, 2023L, 2024L))
  expect_identical(water_year(as_utc("2024-01-01 00:00:00"), start_month = 1), 2024L)
})

test_that("a date stands for the day that starts on it", {
  expect_identical(water_year(as.Date(c("2024-09-30", "2024-10-01"))), c(2023L, 2024L))
  expect_identical(water_year(c("2024-10-01", "2024-10-01 08:00:00")), c(2024L, 2023L))
  expect_identical(water_year(as_utc("2024-10-01"), daily = TRUE), 2024L)
  expect_error(water_year(as_utc("2024-10-01"), daily = NA), "TRUE or FALSE")
})

test_that("record_water_year leaves out the hours before the first water year", {
  # Six-hourly from midnight: 00:00 and 06:00 come before 09:00.
  x <- seq_datetime("2023-10-01 00:00:00", "2024-10-01 12:00:00", by = "6 hours")
  y <- record_water_year(x)
  expect_identical(which(is.na(y)), 1:2)
  expect_identical(y[3], 2023L)
  # The end is not trimmed: 06:00 is in the old year and 12:00 in the new.
  expect_identical(utils::tail(y, 2), c(2023L, 2024L))
  # A record that starts the day before keeps every step.
  expect_false(anyNA(record_water_year(seq_datetime("2023-09-30", "2023-10-03", by = "6 hours"))))
  # Calendar years have no such hours.
  expect_identical(unique(record_water_year(x, start_month = 1)), c(2023L, 2024L))
})

test_that("record_water_year tells daily values from a list of times", {
  days <- seq_datetime("2023-09-30", "2023-10-02", by = "1 day")
  expect_identical(record_water_year(days), c(2022L, 2023L, 2023L))
  expect_identical(record_water_year(as.Date(days)), c(2022L, 2023L, 2023L))
  expect_identical(record_water_year(format(days, "%Y-%m-%d")), c(2022L, 2023L, 2023L))
  # Days stamped at 09:00 need no telling.
  expect_identical(record_water_year(days + 9 * 3600), c(2022L, 2023L, 2023L))
  # Flood peaks: the first is before 09:00 on 1 October, and keeps its year.
  peaks <- as_utc(c("2023-10-01 03:00:00", "2024-02-10 17:15:00"))
  expect_identical(record_water_year(peaks), c(2022L, 2023L))
})

test_that("water_year starts in the month given", {
  x <- as_utc(c("2024-04-01 08:59:00", "2024-04-01 09:00:00", "2024-12-31 00:00:00"))
  expect_identical(water_year(x, start_month = 4), c(2023L, 2024L, 2024L))
  expect_identical(water_year(x, start_month = 1), c(2024L, 2024L, 2024L))
  for (bad in list(0, 13, 4.5, NA, "10", c(1, 2))) {
    expect_error(water_year(x, start_month = bad), "month from 1 to 12")
  }
})

test_that("water_year_label writes both years, across a century too", {
  expect_identical(water_year_label(c(2023, 1999, 2008, NA)),
                   c("2023/24", "1999/00", "2008/09", NA))
  expect_identical(water_year_label(2023L, sep = "-"), "2023-24")
  expect_identical(water_year_label(integer(0)), character(0))
  expect_error(water_year_label("2023"), "whole numbers")
  expect_error(water_year_label(2023.5), "whole numbers")
})

test_that("detect_gaps returns zero rows when no gaps exist", {
  x <- as_utc(c("2024-01-01 00:00:00", "2024-01-01 00:15:00", "2024-01-01 00:30:00"))
  result <- detect_gaps(x, "15 mins")
  expect_equal(nrow(result), 0L)
})

test_that("detect_gaps identifies a single gap correctly", {
  x <- as_utc(c("2024-01-01 00:00:00", "2024-01-01 00:15:00",
                "2024-01-01 01:00:00", "2024-01-01 01:15:00"))
  result <- detect_gaps(x, "15 mins")
  expect_equal(nrow(result), 1L)
  expect_equal(result$n_missing, 2L)
})

test_that("detect_gaps returns empty data frame for fewer than 2 points", {
  result <- detect_gaps(as_utc("2024-01-01"), "15 mins")
  expect_equal(nrow(result), 0L)
  expect_named(result, c("gap_start", "gap_end", "n_missing"))
})

test_that("format_duration formats hours, minutes, seconds", {
  expect_equal(format_duration(8070), "2h 14m 30s")
})

test_that("format_duration formats minutes and seconds only", {
  expect_equal(format_duration(90), "1m 30s")
})

test_that("format_duration formats seconds only", {
  expect_equal(format_duration(45), "45s")
})

test_that("format_duration formats sub-second durations", {
  expect_match(format_duration(0.4), "^0\\.40s$")
})

test_that("is_complete_series returns TRUE for a complete series", {
  x <- as_utc(c("2024-01-01 00:00:00", "2024-01-01 00:15:00", "2024-01-01 00:30:00"))
  expect_true(is_complete_series(x, "2024-01-01 00:00:00", "2024-01-01 00:30:00",
                                 "15 mins"))
})

test_that("is_complete_series returns FALSE when a timestamp is missing", {
  x <- as_utc(c("2024-01-01 00:00:00", "2024-01-01 00:30:00"))
  expect_false(is_complete_series(x, "2024-01-01 00:00:00", "2024-01-01 00:30:00",
                                  "15 mins"))
})

test_that("snap_to_datetime rounds to the nearest interval", {
  x   <- as_utc("2024-01-15 06:37:22")
  out <- snap_to_datetime(x, "15 minutes")
  # 06:37:22 is 7m22s from 06:30 and 7m38s from 06:45, so 06:30 is nearest.
  expect_equal(format(out, "%H:%M", tz = "UTC"), "06:30")
})

test_that("snap_to_datetime returns a POSIXct vector", {
  x <- as_utc("2024-01-15 06:37:22")
  expect_s3_class(snap_to_datetime(x, "1 hour"), "POSIXct")
})
