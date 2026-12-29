write_series <- function(stamps) {
  f <- tempfile(fileext = ".csv")
  writeLines(c("time,value", paste0(stamps, ",1")), f)
  f
}
read_times <- function(stamps, ...) {
  as.numeric(read_hydro_series(write_series(stamps), ...)@readings$dateTime)
}
utc <- function(x) as.numeric(as.POSIXct(x, tz = "UTC"))

# Guard: read as the year 20 AD
test_that("two-digit years are in this century or the last", {
  expect_equal(read_times(c("01/02/20 10:00", "01/02/20 10:15")),
               utc(c("2020-02-01 10:00", "2020-02-01 10:15")))
  expect_equal(as.numeric(parse_datetime(c("01/02/20 10:00", "31/12/99", "01/02/2020 10:00"))),
               utc(c("2020-02-01 10:00", "1999-12-31 00:00", "2020-02-01 10:00")))
})

# Guard: the offset ignored
test_that("an offset from UTC is taken off", {
  stamps <- c("2020-07-01T10:00:00+01:00", "2020-07-01 10:15:00+0100", "2020-07-01T04:30:00-05:00",
              "2020-07-01T09:45:00Z")
  want <- utc(c("2020-07-01 09:00", "2020-07-01 09:15", "2020-07-01 09:30", "2020-07-01 09:45"))
  expect_equal(as.numeric(parse_datetime(stamps)), want)
  expect_equal(read_times(stamps[c(1, 1)][1]), want[1])
  # With the day first, which fread() leaves as text; the file's own zone does not matter.
  day_first <- c("01/07/2020 10:00:00+01:00", "01/07/2020 10:15:00+01:00")
  expect_equal(read_times(day_first), want[1:2])
  expect_equal(read_times(day_first, tz = "America/New_York"), want[1:2])
})

test_that("a time marked pm is not read as a morning", {
  expect_warning(out <- parse_datetime("01/02/2020 09:15 PM"), "could not be parsed")
  expect_true(is.na(out))
  expect_error(read_times(c("01/02/2020 09:15 PM", "01/02/2020 09:30 PM")), "Cannot read the times")
})

# Guard: a river averaging 107 m3/s divided by 1000
test_that("a large river's flow is not taken for litres a second", {
  expect_warning(q <- convert_units(rep(107, 5), "auto", 0.25, "flow"), "averages 107")
  expect_equal(as.numeric(q), rep(107, 5))
  expect_silent(q <- convert_units(rep(201, 5), "auto", 0.25, "flow"))
  expect_equal(as.numeric(q), rep(0.201, 5))
  expect_silent(convert_units(rep(100, 5), "auto", 0.25, "flow"))
  expect_silent(convert_units(rep(107, 5), "m3s", 0.25, "flow"))
})

# Guard: C:/data became /srv/C:/data
test_that("only relative paths are expanded", {
  stay <- list("C:/data/x", "c:\\\\data/x", "dbfs:/mnt/x", "s3://b/k", "abfss://c@a/x", "~/data/x",
               "/srv/x", "https://a/b", "m3/s", "mm/day", "ug/l", "09/12/2024", "2024/12/09 09:00")
  expect_identical(expand_config_paths(stay, "/proj"), stay)
  go <- list("data/x.csv", "data/raw", "../x/y", "./m3/s", "m/s2/x", "rain/2024/12")
  # The end is checked, as Windows puts a drive in front.
  went <- gsub("\\", "/", unlist(expand_config_paths(go, "/proj")), fixed = TRUE)
  expect_true(all(endsWith(went, c("/proj/data/x.csv", "/proj/data/raw", "/x/y", "/proj/m3/s",
                                   "/proj/m/s2/x", "/proj/rain/2024/12"))))
})

# Guard: only the last of two runs kept
test_that("an activity run twice returns both results", {
  register_activity("t_same", function(k) k, package = "reach.utils")
  register_activity("t_none", function() NULL, package = "reach.utils")
  f <- tempfile(fileext = ".yml")
  writeLines(c("activities:", "  - {name: t_same, package: reach.utils, args: {k: 1}}",
               "  - {name: t_none, package: reach.utils}",
               "  - {name: t_same, package: reach.utils, args: {k: 2}}"), f)
  out <- run_pipeline(f)
  expect_equal(out, list("reach.utils::t_same" = 1, "reach.utils::t_none" = NULL,
                         "reach.utils::t_same (2)" = 2))
})

# Guard: 09:00 by the clock in London, an hour before the water year turns
test_that("a water year's bounds are the same moment in any time zone", {
  b <- water_year_bounds(2023, tz = "Europe/London")
  expect_equal(as.numeric(b$start), utc("2023-10-01 09:00"))
  expect_equal(format(b$start, "%H:%M"), "10:00")
  expect_equal(water_year(b$start), 2023L)
  expect_equal(water_year(b$end), 2023L)
})
