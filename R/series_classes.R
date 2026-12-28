# ============================================================
# Tool:         series_classes
# Description:  The classes a rainfall, flow, level or potential evaporation series is held in,
#               shared by every reach package. reach.io and read_hydro_series() return them, and
#               the packages that take a series test for them.
# Flode Module: flode.utils
# Created:      2026-02-01 (in reach.io; moved here 2026-12-28)
# Tier:         2
# Inputs:       Tables of readings
# Outputs:      S7 objects
# Dependencies: S7, data.table
# ============================================================
#
# Two abstract parents hold the properties and the checks:
#   FlodeHydroData    rainfall, flow and level: FlodeRainfall_, FlodeFlow_ and FlodeLevel_, each
#                     Daily and 15min; FlodeSeries for any other quantity or step
#   FlodePotEvapData  potential evaporation: FlodePotEvap_ Daily, Hourly and 15min
# series_class() is the one place that says which class a quantity and a step go in.

# ---- What the constructors share ---------------------------------------------------------

# A table, or an error that says so. Done before anything is worked out from it, so a bad
# `readings` gives this message and not one about a property.
.as_readings_dt <- function(readings) {
  .check(is.data.frame(readings), "`readings` must be a data.table (or data.frame).")
  data.table::as.data.table(readings)
}

#' A date as "YYYY-MM-DD" text
#'
#' Takes a date in any form a caller is likely to give and returns it one way. Text must already be
#' `"YYYY-MM-DD"`: `"01/02/2020"` is ambiguous (1 February or 2 January) and `"2020-02-30"` does
#' not exist, so both are errors.
#'
#' @param x One date: text, a Date, a POSIXct (taken as the date it shows in its own time zone) or
#'   `NA`.
#' @param arg The argument's name, for the error.
#' @return `"YYYY-MM-DD"`, or `NA`.
#' @examples
#' as_date_string(as.Date("2026-01-31"))
#' @export
as_date_string <- function(x, arg = "date") {
  hint <- sprintf(
    "`%s` must be a single date: a \"YYYY-MM-DD\" string, a Date or a POSIXct (or NA).", arg
  )
  .check(length(x) == 1L, hint)
  if (inherits(x, c("Date", "POSIXct"))) {
    return(if (is.na(x)) NA_character_ else format(x, "%Y-%m-%d"))
  }
  if (is.logical(x) && is.na(x)) return(NA_character_)
  .check(is.character(x), hint)
  if (is.na(x)) return(NA_character_)
  .check(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x) && !is.na(as.Date(x, format = "%Y-%m-%d")),
         sprintf("`%s` is not a valid \"YYYY-MM-DD\" date: '%s'.", arg, x))
  x
}

# What is wrong with a table of readings, or NULL.
.readings_problem <- function(dt, required) {
  if (!inherits(dt, "data.table")) return("`readings` must be a data.table.")
  missing <- setdiff(required, names(dt))
  if (length(missing)) {
    return(sprintf("`readings` is missing column(s): %s.", paste(missing, collapse = ", ")))
  }
  if (!inherits(dt$dateTime, "POSIXct")) return("`readings$dateTime` must be POSIXct.")
  if (!inherits(dt$date, "Date")) return("`readings$date` must be Date.")
  if (!is.numeric(dt$value)) return("`readings$value` must be numeric.")
  if ("measure_notation" %in% required && !is.character(dt$measure_notation)) {
    return("`readings$measure_notation` must be character.")
  }
  NULL
}

# ---- Rainfall, flow and level ------------------------------------------------------------

#' Rainfall, flow and level series
#'
#' The classes the reach packages hold a gauge's readings in. `reach.io` returns them from
#' `download_hydrology()`, `read_bronze()` and `read_silver()`, and [read_hydro_series()] returns
#' them from a CSV file, so a function that takes one takes the other. The name gives the
#' quantity and the step.
#'
#' `FlodeSeries` holds anything the other six do not: another step (hourly flow, say), another
#' quantity (temperature), or a series whose quantity is not known. [hydro_series()] picks the
#' class for you.
#'
#' `FlodeHydroData` is the parent of them all and makes no objects itself. To ask whether `x` is
#' one of these, use `S7::S7_inherits(x, FlodeHydroData)`; `x@parameter` says which.
#'
#' @details
#' The class fixes the parameter and the period. `n_rows`, `n_measures` and `downloaded_at` are
#' worked out when the object is made, so `downloaded_at` is not the time of the download.
#' `n_rows` and `n_measures` (the number of different `measure_notation`) do not change if
#' `@readings` is replaced later.
#'
#' The columns and their types are checked. The spacing is not, nor the order, repeated times,
#' units, or whether `date` agrees with `dateTime`. Level is stored as supplied: its datum is
#' neither recorded nor checked. Other columns, such as `quality`, `completeness` or the
#' `extrapolated` that `reach.rate::rate_level()` adds, are kept.
#'
#' @param readings A data.table (or data frame) with columns `dateTime` (POSIXct), `date`
#'   (Date), `value` (numeric: rainfall in mm, flow in m3/s, level in m) and `measure_notation`
#'   (character). `quality` and `completeness` are optional.
#' @param from_date,to_date The dates asked for: `"YYYY-MM-DD"`, a Date, or a POSIXct (taken as
#'   the date it shows in its own time zone). Kept as `"YYYY-MM-DD"`. Any other text is an error.
#' @param source Where the readings came from, as a list. [read_hydro_series()] gives `file`,
#'   `time` and `value` (the columns used) and `step_minutes`.
#' @param parameter For `FlodeSeries`: the quantity, such as `"flow"` or `"temperature"`.
#' @param period_name For `FlodeSeries`: `"daily"`, `"hourly"`, or minutes as in `"30min"`.
#' @return An object of the class named.
#' @examples
#' t <- as.POSIXct("2026-01-01", tz = "UTC") + 900 * 0:3
#' flow <- FlodeFlow_15min(data.frame(dateTime = t, date = as.Date(t), value = c(1, 1.2, 1.5, 1.4),
#'                                    measure_notation = "practice"))
#' flow
#' S7::S7_inherits(flow, FlodeHydroData)
#' @seealso [hydro_series()], [as_data_table()], [FlodePotEvap_Daily]
#' @name hydro_classes
NULL

#' @rdname hydro_classes
#' @format NULL
#' @usage NULL
#' @export
# nolint next: object_name_linter
FlodeHydroData <- S7::new_class(
  "FlodeHydroData",
  abstract = TRUE,
  package = "reach.utils",
  properties = list(
    readings = S7::class_any,
    parameter = S7::class_character,
    period_name = S7::class_character,
    from_date = S7::class_character,
    to_date = S7::class_character,
    n_measures = S7::class_integer,
    n_rows = S7::class_integer,
    downloaded_at = S7::class_any,
    source = S7::class_list
  ),
  validator = function(self) {
    problem <- .readings_problem(self@readings, c("dateTime", "date", "value", "measure_notation"))
    if (!is.null(problem)) return(problem)
    if (length(self@parameter) != 1L) return("`parameter` must be length 1.")
    if (length(self@period_name) != 1L) return("`period_name` must be length 1.")
    NULL
  }
)

# One of the six classes named for their quantity and step.
.new_hydro_class <- function(class_name, class_parameter, class_period) {
  S7::new_class(
    class_name,
    package = "reach.utils",
    parent = FlodeHydroData,
    constructor = function(readings, from_date = NA_character_, to_date = NA_character_,
                           source = list()) {
      readings <- .as_readings_dt(readings)
      S7::new_object(
        S7::S7_object(),
        readings = readings,
        parameter = class_parameter,
        period_name = class_period,
        from_date = as_date_string(from_date, "from_date"),
        to_date = as_date_string(to_date, "to_date"),
        n_measures = data.table::uniqueN(readings$measure_notation),
        n_rows = nrow(readings),
        downloaded_at = Sys.time(),
        source = source
      )
    }
  )
}

#' @rdname hydro_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodeRainfall_Daily <- .new_hydro_class("FlodeRainfall_Daily", "rainfall", "daily")

#' @rdname hydro_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodeRainfall_15min <- .new_hydro_class("FlodeRainfall_15min", "rainfall", "15min")

#' @rdname hydro_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodeFlow_Daily <- .new_hydro_class("FlodeFlow_Daily", "flow", "daily")

#' @rdname hydro_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodeFlow_15min <- .new_hydro_class("FlodeFlow_15min", "flow", "15min")

#' @rdname hydro_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodeLevel_Daily <- .new_hydro_class("FlodeLevel_Daily", "level", "daily")

#' @rdname hydro_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodeLevel_15min <- .new_hydro_class("FlodeLevel_15min", "level", "15min")

#' @rdname hydro_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodeSeries <- S7::new_class(
  "FlodeSeries",
  package = "reach.utils",
  parent = FlodeHydroData,
  constructor = function(readings, parameter = NA_character_, period_name = NA_character_,
                         from_date = NA_character_, to_date = NA_character_, source = list()) {
    readings <- .as_readings_dt(readings)
    S7::new_object(
      S7::S7_object(),
      readings = readings,
      parameter = as.character(parameter),
      period_name = as.character(period_name),
      from_date = as_date_string(from_date, "from_date"),
      to_date = as_date_string(to_date, "to_date"),
      n_measures = data.table::uniqueN(readings$measure_notation),
      n_rows = nrow(readings),
      downloaded_at = Sys.time(),
      source = source
    )
  }
)

# ---- Potential evaporation ---------------------------------------------------------------

#' Potential evaporation series
#'
#' Daily, hourly and 15-minute potential evaporation, in mm per step. `reach.io` makes them, and
#' [read_hydro_series()] returns them for a file read with `parameter = "pe"`.
#'
#' `FlodePotEvapData` is the parent of the three and makes no objects itself. To ask whether `x`
#' is one of these, use `S7::S7_inherits(x, FlodePotEvapData)`.
#'
#' @details
#' No source gives potential evaporation at 15 minutes, so a 15-minute series says how it was
#' made in `disagg_method`. [disagg_to_15min()] fills it in. A series read from a file at
#' 15 minutes has `"as_supplied"`: split before it reached here, by a method not known.
#' `is_calculated` is always `TRUE` for one. `created_at` is when the object was made.
#'
#' The columns and their types are checked, as for [FlodeFlow_Daily]. The spacing, order and
#' units are not.
#'
#' @param readings A data.table (or data frame) with columns `dateTime` (POSIXct), `date`
#'   (Date) and `value` (numeric, mm per step). Other columns are kept.
#' @param source_name Where the values came from, such as `"CHESS-PE"`.
#' @param disagg_method How a 15-minute series was made: `"uniform_hourly"`, `"uniform_daily"`
#'   or `"as_supplied"`.
#' @param from_date,to_date The dates asked for: `"YYYY-MM-DD"`, a Date, or a POSIXct (taken as
#'   the date it shows in its own time zone). Kept as `"YYYY-MM-DD"`. Any other text is an error.
#' @param source Where the readings came from, as a list, as for [FlodeFlow_Daily].
#' @return An object of the class named.
#' @examples
#' t <- as.POSIXct("2026-06-01", tz = "UTC") + 86400 * 0:2
#' FlodePotEvap_Daily(data.frame(dateTime = t, date = as.Date(t), value = c(2.1, 2.4, 1.8)),
#'                    source_name = "practice")
#' @seealso [disagg_to_15min()], [as_data_table()], [FlodeFlow_Daily]
#' @name pe_classes
NULL

#' @rdname pe_classes
#' @format NULL
#' @usage NULL
#' @export
# nolint next: object_name_linter
FlodePotEvapData <- S7::new_class(
  "FlodePotEvapData",
  abstract = TRUE,
  package = "reach.utils",
  properties = list(
    readings = S7::class_any,
    period_name = S7::class_character,
    source_name = S7::class_character,
    from_date = S7::class_character,
    to_date = S7::class_character,
    n_rows = S7::class_integer,
    created_at = S7::class_any,
    source = S7::class_list
  ),
  validator = function(self) {
    problem <- .readings_problem(self@readings, c("dateTime", "date", "value"))
    if (!is.null(problem)) return(problem)
    if (length(self@period_name) != 1L ||
          !self@period_name %in% c("daily", "hourly", "15min")) {
      return("`period_name` must be one of \"daily\", \"hourly\", \"15min\".")
    }
    if (length(self@source_name) != 1L) {
      return("`source_name` must be a length-1 character scalar.")
    }
    NULL
  }
)

# A potential evaporation class whose step a source can give.
.new_pe_class <- function(class_name, class_period) {
  S7::new_class(
    class_name,
    package = "reach.utils",
    parent = FlodePotEvapData,
    constructor = function(readings, source_name = NA_character_, from_date = NA_character_,
                           to_date = NA_character_, source = list()) {
      readings <- .as_readings_dt(readings)
      S7::new_object(
        S7::S7_object(),
        readings = readings,
        period_name = class_period,
        source_name = source_name,
        from_date = as_date_string(from_date, "from_date"),
        to_date = as_date_string(to_date, "to_date"),
        n_rows = nrow(readings),
        created_at = Sys.time(),
        source = source
      )
    }
  )
}

#' @rdname pe_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodePotEvap_Daily <- .new_pe_class("FlodePotEvap_Daily", "daily")

#' @rdname pe_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodePotEvap_Hourly <- .new_pe_class("FlodePotEvap_Hourly", "hourly")

#' @rdname pe_classes
#' @format NULL
#' @export
# nolint next: object_name_linter
FlodePotEvap_15min <- S7::new_class(
  "FlodePotEvap_15min",
  package = "reach.utils",
  parent = FlodePotEvapData,
  properties = list(is_calculated = S7::class_logical, disagg_method = S7::class_character),
  # disagg_method has no usable default on purpose: the validator refuses NA, so whoever makes
  # one says how.
  constructor = function(readings, source_name = NA_character_, from_date = NA_character_,
                         to_date = NA_character_, disagg_method = NA_character_,
                         source = list()) {
    readings <- .as_readings_dt(readings)
    S7::new_object(
      S7::S7_object(),
      readings = readings,
      period_name = "15min",
      source_name = source_name,
      from_date = as_date_string(from_date, "from_date"),
      to_date = as_date_string(to_date, "to_date"),
      n_rows = nrow(readings),
      created_at = Sys.time(),
      source = source,
      is_calculated = TRUE,
      disagg_method = disagg_method
    )
  },
  validator = function(self) {
    if (!isTRUE(self@is_calculated)) {
      return("`is_calculated` must be TRUE for FlodePotEvap_15min.")
    }
    valid <- c("uniform_hourly", "uniform_daily", "as_supplied")
    if (length(self@disagg_method) != 1L || !self@disagg_method %in% valid) {
      return(sprintf("`disagg_method` must be one of: %s.", paste(valid, collapse = ", ")))
    }
    NULL
  }
)

# ---- Which class -------------------------------------------------------------------------

#' The class for a quantity and a step
#'
#' @param parameter `"rainfall"`, `"flow"`, `"level"` or `"pe"`.
#' @param period_name `"daily"`, `"15min"`, or `"hourly"` for potential evaporation.
#' @return The class, which is also the function that makes one, or `NULL` if none is named for
#'   that quantity and step. [hydro_series()] then uses [FlodeSeries].
#' @examples
#' series_class("flow", "15min")
#' series_class("flow", "hourly")
#' @seealso [hydro_series()]
#' @export
series_class <- function(parameter, period_name) {
  .check(is.character(parameter) && length(parameter) == 1L &&
           is.character(period_name) && length(period_name) == 1L,
         "parameter and period_name must each be one string")
  switch(paste(parameter, period_name),
         "rainfall daily" = FlodeRainfall_Daily,
         "rainfall 15min" = FlodeRainfall_15min,
         "flow daily" = FlodeFlow_Daily,
         "flow 15min" = FlodeFlow_15min,
         "level daily" = FlodeLevel_Daily,
         "level 15min" = FlodeLevel_15min,
         "pe daily" = FlodePotEvap_Daily,
         "pe hourly" = FlodePotEvap_Hourly,
         "pe 15min" = FlodePotEvap_15min,
         NULL)
}

# A step's name from its minutes, and its minutes from its name. NA for one not known.
.period_name <- function(minutes) {
  if (length(minutes) != 1L || !is.finite(minutes) || minutes <= 0) return(NA_character_)
  if (isTRUE(all.equal(minutes, 1440))) return("daily")
  if (isTRUE(all.equal(minutes, 60))) return("hourly")
  sprintf("%gmin", minutes)
}

.period_minutes <- function(period_name) {
  if (period_name %in% "daily") return(1440)
  if (period_name %in% "hourly") return(60)
  if (!grepl("^[0-9.]+min$", period_name)) return(NA_real_)
  as.numeric(sub("min$", "", period_name))
}

# The step of a series of times, in minutes: the middle one, so gaps do not count.
.median_step <- function(time) {
  if (length(time) < 2L) NA_real_ else stats::median(diff(as.numeric(time))) / 60
}

#' Hold a series in the right class
#'
#' Makes a [FlodeFlow_15min], [FlodeRainfall_Daily], [FlodePotEvap_Hourly] and so on from a table
#' of readings, whichever the quantity and the step call for. Where no class is named for them,
#' it makes a [FlodeSeries].
#'
#' @param readings A data.table (or data frame) with columns `dateTime` (POSIXct) and `value`.
#'   `date` is worked out from `dateTime`, in UTC, if missing. Other columns are kept.
#' @param parameter `"rainfall"`, `"flow"`, `"level"`, `"pe"`, another quantity by name, or
#'   `NULL` if not known.
#' @param period_name The step: `"daily"`, `"hourly"` or minutes, as in `"15min"`. By default
#'   the middle step of the times.
#' @param measure_notation A name for the series, where `readings` has no such column.
#' @param from_date,to_date The dates the series covers; by default, its first and last.
#' @param source Where the readings came from, as a list.
#' @return A series object.
#' @examples
#' t <- as.POSIXct("2026-01-01", tz = "UTC") + 3600 * 0:3
#' hydro_series(data.frame(dateTime = t, value = c(1, 1.2, 1.5, 1.4)), "flow")
#' @seealso [series_class()], [read_hydro_series()], [series_step_minutes()]
#' @export
hydro_series <- function(readings, parameter = NULL, period_name = NULL,
                         measure_notation = "series", from_date = NULL, to_date = NULL,
                         source = list()) {
  readings <- data.table::copy(.as_readings_dt(readings))
  .check(all(c("dateTime", "value") %in% names(readings)) &&
           inherits(readings$dateTime, "POSIXct"),
         "readings needs a POSIXct dateTime column and a value column")
  # By name: `$` would take dateTime for a missing date.
  if (!"date" %in% names(readings)) {
    data.table::set(readings, j = "date", value = as.Date(readings$dateTime, tz = "UTC"))
  }
  if (!"measure_notation" %in% names(readings)) {
    data.table::set(readings, j = "measure_notation",
                    value = rep(as.character(measure_notation), length.out = nrow(readings)))
  }
  lead <- c("dateTime", "date", "value", "measure_notation")
  data.table::setcolorder(readings, c(lead, setdiff(names(readings), lead)))
  parameter <- parameter %||% NA_character_
  period_name <- period_name %||% .period_name(.median_step(readings$dateTime))
  dated <- function(given, pick) {
    if (!is.null(given)) return(given)
    if (nrow(readings)) pick(readings$date) else NA_character_
  }
  args <- list(readings = readings, from_date = dated(from_date, min),
               to_date = dated(to_date, max), source = source)
  cls <- series_class(parameter, period_name)
  if (is.null(cls)) {
    cls <- FlodeSeries
    args <- c(args, list(parameter = parameter, period_name = period_name))
  } else if (parameter == "pe") {
    args$source_name <- basename(as.character(source$file %||% NA_character_))
    if (period_name == "15min") args$disagg_method <- "as_supplied"
  }
  do.call(cls, args)
}

#' The step of a series, in minutes
#'
#' @param x A series object, such as a [FlodeFlow_15min].
#' @return Minutes: 1440 for daily, 60 for hourly, 15 for 15-minute. `NA` where the step is not
#'   known, or `x` is not a series object.
#' @examples
#' t <- as.POSIXct("2026-01-01", tz = "UTC") + 3600 * 0:3
#' series_step_minutes(hydro_series(data.frame(dateTime = t, value = 1:4), "flow"))
#' @export
series_step_minutes <- function(x) {
  if (!.is_series(x)) return(NA_real_)
  .period_minutes(x@period_name)
}

.is_series <- function(x) {
  S7::S7_inherits(x, FlodeHydroData) || S7::S7_inherits(x, FlodePotEvapData)
}

# ---- Tables ------------------------------------------------------------------------------

#' The readings of a series as a table
#'
#' @details
#' The table is the one in the object, not a copy, so changing it by reference (`:=`, `set()`,
#' `setorder()`) changes the object too. Take a `data.table::copy()` first. `as.data.frame()`
#' and [as_long()] both give a copy.
#'
#' @param x A series object, such as a [FlodeFlow_15min] or a [FlodePotEvap_Daily].
#' @param ... Not used.
#' @return A data.table of readings.
#' @examples
#' t <- as.POSIXct("2026-01-01", tz = "UTC") + 900 * 0:3
#' flow <- hydro_series(data.frame(dateTime = t, value = c(1, 1.2, 1.5, 1.4)), "flow")
#' as_data_table(flow)
#' @export
as_data_table <- S7::new_generic("as_data_table", "x")

S7::method(as_data_table, FlodeHydroData) <- function(x, ...) x@readings
S7::method(as_data_table, FlodePotEvapData) <- function(x, ...) x@readings

#' A series in long format
#'
#' Adds a `parameter` column, so the tables of several quantities can be bound into one. Use
#' `data.table::rbindlist()` with `fill = TRUE` if some have columns the others lack.
#'
#' @param x A series object, such as a [FlodeFlow_15min]. There is no method for potential
#'   evaporation.
#' @param ... Not used.
#' @return A new data.table with columns `parameter`, `measure_notation`, `date`, `dateTime` and
#'   `value`, then any others.
#' @examples
#' t <- as.POSIXct("2026-01-01", tz = "UTC") + 900 * 0:3
#' as_long(hydro_series(data.frame(dateTime = t, value = c(1, 1.2, 1.5, 1.4)), "flow"))
#' @export
as_long <- S7::new_generic("as_long", "x")

S7::method(as_long, FlodeHydroData) <- function(x, ...) {
  dt <- data.table::copy(x@readings)
  data.table::set(dt, j = "parameter", value = rep(x@parameter, nrow(dt)))
  data.table::setcolorder(dt, c("parameter", "measure_notation", "date", "dateTime", "value"))
  dt
}

# ---- Splitting potential evaporation -----------------------------------------------------

#' Split potential evaporation into 15-minute steps
#'
#' Shares each hourly value equally over four steps, or each daily value over 96. Values must be
#' totals (mm); convert rates first.
#'
#' @details
#' An hourly `dateTime` is taken as the start of its hour. Daily values start at the beginning of
#' `date`, in the time zone of `dateTime` (UTC if it has none), and every day has 96 steps, so a
#' zone with a clock change does not line up on those days. `date` is worked out again from the
#' new `dateTime`. Other columns are repeated, a missing value stays missing, and `x` is not
#' changed.
#'
#' @param x A [FlodePotEvap_Daily] or [FlodePotEvap_Hourly].
#' @param ... Not used.
#' @return A [FlodePotEvap_15min].
#' @examples
#' t <- as.POSIXct("2026-06-01", tz = "UTC") + 86400 * 0:2
#' daily <- FlodePotEvap_Daily(data.frame(dateTime = t, date = as.Date(t), value = c(2, 2.4, 1.8)))
#' disagg_to_15min(daily)
#' @export
disagg_to_15min <- S7::new_generic("disagg_to_15min", "x")

# Each row of `x` becomes `n` rows a quarter of an hour apart, from `start`, its value shared.
.split_pe <- function(x, start, n, method) {
  row <- rep(seq_len(nrow(x@readings)), each = n)
  out <- data.table::as.data.table(lapply(x@readings, function(column) column[row]))
  time <- start[row] + rep(900 * (seq_len(n) - 1), times = nrow(x@readings))
  data.table::set(out, j = "dateTime", value = time)
  data.table::set(out, j = "date", value = as.Date(time))
  data.table::set(out, j = "value", value = out$value / n)
  FlodePotEvap_15min(out, source_name = x@source_name, from_date = x@from_date,
                     to_date = x@to_date, disagg_method = method, source = x@source)
}

S7::method(disagg_to_15min, FlodePotEvap_Hourly) <- function(x, ...) {
  .split_pe(x, x@readings$dateTime, 4L, "uniform_hourly")
}

S7::method(disagg_to_15min, FlodePotEvap_Daily) <- function(x, ...) {
  tz <- attr(x@readings$dateTime, "tzone")
  tz <- if (is.null(tz) || !nzchar(tz[1])) "UTC" else tz[1]
  .split_pe(x, as.POSIXct(x@readings$date, tz = tz), 96L, "uniform_daily")
}

# ---- Printing ----------------------------------------------------------------------------

.s7_print <- S7::new_external_generic("base", "print", "x")
.s7_as_data_frame <- S7::new_external_generic("base", "as.data.frame", "x")

# The properties by name, so what `@` reaches can be seen, then the readings' columns.
.print_series <- function(x, names, made) {
  cat(sprintf("<%s>\n", class(x)[1L]), "Slots (@):\n", sep = "")
  line <- function(name, value) cat(sprintf("  %-15s %s\n", paste0("@", name), value))
  for (name in names) line(name, format(S7::prop(x, name), big.mark = ","))
  line(made, format(S7::prop(x, made), "%Y-%m-%d %H:%M:%S %Z"))
  s <- x@source
  if (!is.null(s$file)) {
    line("source", sprintf("%s, columns %s and %s", basename(s$file), s$time, s$value))
  }
  dt <- x@readings
  line("readings", sprintf("data.table [%s \u00d7 %d], %d missing",
                           format(nrow(dt), big.mark = ","), ncol(dt), sum(!is.finite(dt$value))))
  cat(sprintf("      %-24s %s\n", paste0("$", names(dt)),
              vapply(dt, function(column) class(column)[1L], "")), sep = "")
  invisible(x)
}

S7::method(.s7_print, FlodeHydroData) <- function(x, ...) {
  .print_series(x, c("parameter", "period_name", "from_date", "to_date", "n_measures", "n_rows"),
                "downloaded_at")
}

S7::method(.s7_print, FlodePotEvapData) <- function(x, ...) {
  extra <- if (S7::S7_inherits(x, FlodePotEvap_15min)) c("disagg_method", "is_calculated")
  .print_series(x, c("source_name", "period_name", "from_date", "to_date", "n_rows", extra),
                "created_at")
}

# nolint next: object_name_linter
S7::method(.s7_as_data_frame, FlodeHydroData) <- function(x, ...) as.data.frame(x@readings)
# nolint next: object_name_linter
S7::method(.s7_as_data_frame, FlodePotEvapData) <- function(x, ...) as.data.frame(x@readings)

.onLoad <- function(libname, pkgname) S7::methods_register()
