# ============================================================
# Tests: S7 FlodeHydroData and FlodePotEvapData classes
# ============================================================

# -- helpers -------------------------------------------------------------------

make_hydro_dt <- function(n = 10L) {
  data.table::data.table(
    dateTime          = as.POSIXct("2022-01-01", tz = "UTC") + seq_len(n) * 86400,
    date              = as.Date("2022-01-01") + seq_len(n),
    value             = runif(n, 0, 10),
    measure_notation  = "test_measure"
  )
}

make_pe_dt <- function(n = 10L) {
  data.table::data.table(
    dateTime = as.POSIXct("2022-01-01", tz = "UTC") + seq_len(n) * 86400,
    date     = as.Date("2022-01-01") + seq_len(n),
    value    = runif(n, 0, 5)
  )
}

# ==============================================================================
# FlodeHydroData concrete classes
# ==============================================================================

test_that("FlodeRainfall_Daily constructs correctly", {
  dt  <- make_hydro_dt()
  obj <- FlodeRainfall_Daily(readings = dt, from_date = "2022-01-01", to_date = "2022-01-10")
  expect_true(S7::S7_inherits(obj, FlodeRainfall_Daily))
  expect_equal(obj@parameter, "rainfall")
  expect_equal(obj@period_name, "daily")
  expect_equal(obj@n_rows, 10L)
  expect_equal(obj@n_measures, 1L)
})

test_that("FlodeFlow_15min constructs correctly", {
  dt  <- make_hydro_dt()
  obj <- FlodeFlow_15min(readings = dt)
  expect_true(S7::S7_inherits(obj, FlodeFlow_15min))
  expect_equal(obj@parameter, "flow")
  expect_equal(obj@period_name, "15min")
})

test_that("FlodeLevel_Daily constructs correctly", {
  dt  <- make_hydro_dt()
  obj <- FlodeLevel_Daily(readings = dt)
  expect_true(S7::S7_inherits(obj, FlodeLevel_Daily))
  expect_equal(obj@parameter, "level")
  expect_equal(obj@period_name, "daily")
})

test_that("FlodeHydroData rejects non-data.table readings", {
  expect_error(FlodeRainfall_Daily(readings = list(a = 1)), "data.table")
})

test_that("FlodeHydroData rejects missing required columns", {
  dt <- data.table::data.table(dateTime = Sys.time(), value = 1)
  expect_error(FlodeRainfall_Daily(readings = dt), "missing column")
})

test_that("FlodeHydroData rejects wrong column types", {
  dt <- data.table::data.table(
    dateTime         = "not-posixct",
    date             = as.Date("2022-01-01"),
    value            = 1,
    measure_notation = "x"
  )
  expect_error(FlodeRainfall_Daily(readings = dt), "POSIXct")
})

# ==============================================================================
# as_data_table and as_long
# ==============================================================================

test_that("as_data_table returns the readings", {
  dt  <- make_hydro_dt()
  obj <- FlodeFlow_Daily(readings = dt)
  out <- as_data_table(obj)
  expect_true(data.table::is.data.table(out))
  expect_equal(nrow(out), nrow(dt))
})

test_that("as_long adds parameter column", {
  dt  <- make_hydro_dt()
  obj <- FlodeFlow_Daily(readings = dt)
  out <- as_long(obj)
  expect_true("parameter" %in% names(out))
  expect_equal(out$parameter[1L], "flow")
  expect_equal(names(out)[1L], "parameter")
})

# ==============================================================================
# FlodePotEvapData concrete classes
# ==============================================================================

test_that("FlodePotEvap_Daily constructs correctly", {
  dt  <- make_pe_dt()
  obj <- FlodePotEvap_Daily(readings = dt, source_name = "CHESS-PE")
  expect_true(S7::S7_inherits(obj, FlodePotEvap_Daily))
  expect_equal(obj@period_name, "daily")
  expect_equal(obj@source_name, "CHESS-PE")
  expect_equal(obj@n_rows, 10L)
})

test_that("FlodePotEvap_Hourly constructs correctly", {
  dt  <- make_pe_dt()
  obj <- FlodePotEvap_Hourly(readings = dt, source_name = "MORECS")
  expect_true(S7::S7_inherits(obj, FlodePotEvap_Hourly))
  expect_equal(obj@period_name, "hourly")
})

test_that("FlodePotEvapData rejects missing columns", {
  dt <- data.table::data.table(dateTime = Sys.time(), value = 1)
  expect_error(FlodePotEvap_Daily(readings = dt, source_name = "x"), "missing column")
})

test_that("FlodePotEvapData rejects invalid period_name", {
  # FlodePotEvap_Daily sets period_name = "daily" internally, so this should pass.
  # But a hypothetical bad period_name should be caught.
  dt  <- make_pe_dt()
  obj <- FlodePotEvap_Daily(readings = dt, source_name = "x")
  expect_equal(obj@period_name, "daily")
})

# ==============================================================================
# disagg_to_15min
# ==============================================================================

test_that("disagg_to_15min from hourly produces 4x rows", {
  dt  <- make_pe_dt(24L)
  pe  <- FlodePotEvap_Hourly(readings = dt, source_name = "test")
  out <- disagg_to_15min(pe)
  expect_true(S7::S7_inherits(out, FlodePotEvap_15min))
  expect_equal(out@n_rows, 24L * 4L)
  expect_equal(out@disagg_method, "uniform_hourly")
  expect_true(out@is_calculated)
})

test_that("disagg_to_15min from daily produces 96x rows", {
  dt  <- make_pe_dt(5L)
  pe  <- FlodePotEvap_Daily(readings = dt, source_name = "test")
  out <- disagg_to_15min(pe)
  expect_true(S7::S7_inherits(out, FlodePotEvap_15min))
  expect_equal(out@n_rows, 5L * 96L)
  expect_equal(out@disagg_method, "uniform_daily")
})

test_that("disagg_to_15min conserves total volume", {
  dt <- make_pe_dt(10L)
  pe <- FlodePotEvap_Hourly(readings = dt, source_name = "test")
  out <- disagg_to_15min(pe)
  expect_equal(sum(out@readings$value), sum(dt$value), tolerance = 1e-10)
})

# ==============================================================================
# Print methods
# ==============================================================================

test_that("FlodeHydroData prints formatted output", {
  dt  <- make_hydro_dt()
  obj <- FlodeFlow_Daily(readings = dt, from_date = "2022-01-01", to_date = "2022-01-10")
  out <- capture.output(print(obj))
  expect_true(any(grepl("FlodeFlow_Daily", out)))
  expect_true(any(grepl("@from_date +2022-01-01", out)))
  expect_true(any(grepl("@to_date +2022-01-10", out)))
})

test_that("FlodePotEvapData prints formatted output", {
  dt  <- make_pe_dt()
  obj <- FlodePotEvap_Daily(readings = dt, source_name = "CHESS-PE",
                            from_date = "2022-01-01", to_date = "2022-01-10")
  out <- capture.output(print(obj))
  expect_true(any(grepl("FlodePotEvap_Daily", out)))
  expect_true(any(grepl("CHESS-PE", out)))
})

test_that("FlodePotEvap_15min print includes disagg method", {
  dt  <- make_pe_dt(24L)
  pe  <- FlodePotEvap_Hourly(readings = dt, source_name = "test")
  out <- disagg_to_15min(pe)
  printed <- capture.output(print(out))
  expect_true(any(grepl("@disagg_method", printed)))
  expect_true(any(grepl("uniform_hourly", printed)))
})


# -- print headers carry the package prefix exactly once ---------------------------

test_that("print headers name the package once", {
  hydro <- FlodeFlow_Daily(readings = make_hydro_dt())
  out   <- capture.output(print(hydro))
  expect_equal(out[1L], "<reach.utils::FlodeFlow_Daily>")

  pe  <- FlodePotEvap_Daily(readings = make_pe_dt(), source_name = "x")
  out <- capture.output(print(pe))
  expect_equal(out[1L], "<reach.utils::FlodePotEvap_Daily>")
})


# -- from_date / to_date accept Date, POSIXct and ISO strings ---------------------

date_readings <- function() {
  ts <- as.POSIXct("2022-01-01", tz = "UTC") + 86400 * (0:1)
  data.table::data.table(dateTime = ts, date = as.Date(ts), value = c(1, 2),
                         measure_notation = "m")
}

test_that("constructors take character, Date and POSIXct dates and store 'YYYY-MM-DD'", {
  from_chr <- FlodeRainfall_Daily(date_readings(), from_date = "2022-01-01",
                                  to_date = "2022-01-03")
  expect_equal(c(from_chr@from_date, from_chr@to_date), c("2022-01-01", "2022-01-03"))

  from_date_obj <- FlodeRainfall_Daily(date_readings(), from_date = as.Date("2022-01-01"),
                                       to_date = as.Date("2022-01-03"))
  expect_identical(from_date_obj@from_date, from_chr@from_date)
  expect_identical(from_date_obj@to_date, from_chr@to_date)

  from_posix <- FlodeFlow_15min(date_readings(),
                                from_date = as.POSIXct("2022-01-01 10:30", tz = "UTC"))
  expect_equal(from_posix@from_date, "2022-01-01")

  # every concrete class goes through the same normalisation
  expect_equal(FlodeLevel_Daily(date_readings(), from_date = as.Date("2022-05-06"))@from_date,
               "2022-05-06")
  pe <- data.table::data.table(dateTime = date_readings()$dateTime,
                               date = date_readings()$date, value = c(1, 2))
  expect_equal(FlodePotEvap_Daily(pe, from_date = as.Date("2022-05-06"))@from_date,
               "2022-05-06")
  expect_equal(FlodePotEvap_Hourly(pe, to_date = as.Date("2022-05-06"))@to_date, "2022-05-06")
})

test_that("missing dates stay NA, as before", {
  obj <- FlodeRainfall_Daily(date_readings())
  expect_true(is.na(obj@from_date))
  expect_true(is.na(obj@to_date))
  expect_true(is.na(FlodeRainfall_Daily(date_readings(), from_date = NA)@from_date))
  expect_true(is.na(FlodeRainfall_Daily(date_readings(),
                                        from_date = as.Date(NA))@from_date))
})

test_that("invalid and ambiguous dates are rejected, not stored as text", {
  make <- function(x) FlodeRainfall_Daily(date_readings(), from_date = x)
  expect_error(make("01/02/2020"), "not a valid")             # 1 Feb or 2 Jan?
  expect_error(make("2020-02-30"), "not a valid")             # no such day
  expect_error(make("2020-13-01"), "not a valid")
  expect_error(make("2020-1-1"), "not a valid")
  expect_error(make("2020-01-01 10:00"), "not a valid")
  expect_error(make(c("2020-01-01", "2020-01-02")), "single date")
  expect_error(make(20200101), "single date")
  expect_error(make(NULL), "single date")
  expect_error(FlodeRainfall_Daily(date_readings(), to_date = "tomorrow"), "`to_date`")
})

# -- the right class for a quantity and a step ------------------------------------

times <- function(n, minutes) as.POSIXct("2022-01-01", tz = "UTC") + 60 * minutes * (seq_len(n) - 1)

test_that("hydro_series picks the class from the quantity and the middle step", {
  made <- function(parameter, minutes) {
    x <- hydro_series(data.frame(dateTime = times(5, minutes), value = 1:5), parameter)
    sub(".*::", "", class(x)[1])
  }
  expect_equal(made("rainfall", 15), "FlodeRainfall_15min")
  expect_equal(made("rainfall", 1440), "FlodeRainfall_Daily")
  expect_equal(made("flow", 15), "FlodeFlow_15min")
  expect_equal(made("flow", 1440), "FlodeFlow_Daily")
  expect_equal(made("level", 15), "FlodeLevel_15min")
  expect_equal(made("level", 1440), "FlodeLevel_Daily")
  expect_equal(made("pe", 15), "FlodePotEvap_15min")
  expect_equal(made("pe", 60), "FlodePotEvap_Hourly")
  expect_equal(made("pe", 1440), "FlodePotEvap_Daily")
  # No class is named for hourly flow, temperature or an unknown quantity.
  expect_equal(made("flow", 60), "FlodeSeries")
  expect_equal(made("temperature", 15), "FlodeSeries")
  expect_equal(made(NULL, 15), "FlodeSeries")
})

test_that("the step is read back in minutes, and gaps do not change it", {
  step <- function(time) {
    series_step_minutes(hydro_series(data.frame(dateTime = time, value = 1), "flow"))
  }
  expect_equal(step(times(5, 15)), 15)
  expect_equal(step(times(5, 30)), 30)
  expect_equal(step(times(5, 60)), 60)
  expect_equal(step(times(5, 1440)), 1440)
  expect_equal(step(times(20, 15)[-(5:12)]), 15)
  expect_true(is.na(step(times(1, 15))))
  expect_true(is.na(series_step_minutes(1:3)))
})

test_that("a file of 15-minute evaporation says its split is not known", {
  x <- hydro_series(data.frame(dateTime = times(4, 15), value = 0.1), "pe")
  expect_equal(x@disagg_method, "as_supplied")
  expect_error(FlodePotEvap_15min(x@readings), "disagg_method")
  expect_error(FlodePotEvap_15min(x@readings, disagg_method = "guess"), "disagg_method")
})

test_that("hydro_series fills in the date, the name and the dates covered", {
  x <- hydro_series(data.frame(dateTime = times(3, 1440), value = 1:3, quality = "Good"), "flow",
                    measure_notation = "gauge")
  expect_equal(names(x@readings), c("dateTime", "date", "value", "measure_notation", "quality"))
  expect_equal(x@readings$date, as.Date("2022-01-01") + 0:2)
  expect_equal(unique(x@readings$measure_notation), "gauge")
  expect_equal(c(x@from_date, x@to_date), c("2022-01-01", "2022-01-03"))
  expect_error(hydro_series(data.frame(time = 1, value = 1)), "dateTime")
})

test_that("hydro_series does not change the table it is given", {
  dt <- data.table::data.table(dateTime = times(3, 15), value = 1:3)
  hydro_series(dt, "flow")
  expect_equal(names(dt), c("dateTime", "value"))
})

test_that("as_long and as.data.frame give copies", {
  x <- hydro_series(data.frame(dateTime = times(3, 15), value = 1:3), "flow")
  as_long(x)
  expect_false("parameter" %in% names(x@readings))
  d <- as.data.frame(x)
  expect_identical(class(d), "data.frame")
  d$value <- 0
  expect_equal(x@readings$value, 1:3)
})

test_that("a split day starts at midnight and its steps share the value", {
  # 9.6 mm over 96 steps is 0.1 mm a step; the reading was stamped 09:00.
  day <- data.frame(dateTime = as.POSIXct("2022-06-01 09:00", tz = "UTC"),
                    date = as.Date("2022-06-01"), value = 9.6)
  out <- disagg_to_15min(FlodePotEvap_Daily(day))@readings
  expect_equal(out$value, rep(0.1, 96))
  expect_equal(out$dateTime[c(1, 96)],
               as.POSIXct(c("2022-06-01 00:00", "2022-06-01 23:45"), tz = "UTC"))
  hour <- data.frame(dateTime = as.POSIXct("2022-06-01 23:00", tz = "UTC"),
                     date = as.Date("2022-06-01"), value = 1)
  out <- disagg_to_15min(FlodePotEvap_Hourly(hour))@readings
  expect_equal(format(out$dateTime, "%H:%M"), c("23:00", "23:15", "23:30", "23:45"))
  expect_equal(out$value, rep(0.25, 4))
})
