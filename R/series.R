# Hydrometric series: read from CSV files, put on one time step, converted to the models' units and
# filled, each step noted on the series.

.check <- function(ok, message) if (!isTRUE(ok)) stop(message, call. = FALSE)

`%||%` <- function(a, b) if (!is.null(a)) a else b

# One finite number between `lo` and `hi` (above `lo` when `strict`).
.scalar <- function(x, lo = -Inf, hi = Inf, strict = FALSE) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && (x > lo || (!strict && x == lo)) && x <= hi
}

# ---- Preparation notes -------------------------------------------------------------------

# Each preparation step adds a row to a series' "pdm_prep" attribute. Notes survive data frames,
# data.tables, element assignment and arithmetic, but not subsetting.
.add_note <- function(x, step, detail) {
  notes <- attr(x, "pdm_prep") %||% data.frame(step = character(0), detail = character(0))
  attr(x, "pdm_prep") <- rbind(notes, data.frame(step = step, detail = detail))
  x
}

#' What was done to a series before registration
#'
#' Every preparation function ([read_hydro_series()], [align_series()], [convert_units()],
#' [fill_gaps()], [zero_negatives()]) notes what it did on the series it returns.
#' `preparation_notes()` lists those notes. `reach.hydro::register_data()` writes them into the
#' calibration log, so a reviewer can see, for instance, that 412 steps of evaporation were
#' interpolated and three negative rain values set to zero.
#'
#' Notes travel with a vector through data frames, data.tables, assignment and arithmetic, but
#' subsetting (`x[1:100]`) drops them: prepare the whole series, then register it.
#'
#' @param x A prepared series, or a data frame of them (such as forcing).
#' @return A data frame with columns `series`, `step` and `detail`; no rows if nothing is noted.
#' @examples
#' rain <- c(0, 1.2, NA, 0.4, -0.1)
#' rain <- zero_negatives(fill_gaps(rain, "zero", label = "rain"), label = "rain")
#' preparation_notes(rain)
#' @seealso `reach.hydro::check_inputs()`, `reach.hydro::register_data()`
#' @export
preparation_notes <- function(x) {
  one <- function(v, name) {
    n <- attr(v, "pdm_prep")
    if (is.null(n) || !nrow(n)) return(NULL)
    data.frame(series = name, step = n$step, detail = n$detail)
  }
  out <- if (is.data.frame(x)) {
    do.call(rbind, lapply(names(x), function(name) one(x[[name]], name)))
  } else {
    one(x, attr(x, "pdm_label") %||% "series")
  }
  out %||% data.frame(series = character(0), step = character(0), detail = character(0))
}

# ---- Reading -----------------------------------------------------------------------------

.time_formats <- c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%dT%H:%M:%SZ",
                   "%Y-%m-%dT%H:%M:%S", "%d/%m/%Y %H:%M:%S", "%d/%m/%Y %H:%M",
                   "%d-%m-%Y %H:%M", "%Y/%m/%d %H:%M", "%Y-%m-%d", "%d/%m/%Y",
                   "%d/%m/%y %H:%M:%S", "%d/%m/%y %H:%M", "%d/%m/%y")

.time_parts <- list(year = c("year", "years", "yr"), month = c("month", "months", "mon"),
                    day = c("day", "days"), hour = c("hour", "hours", "hr", "hrs"),
                    minute = c("minute", "minutes", "min", "mins"),
                    second = c("second", "seconds", "sec", "secs"))

#' Read a hydrometric series from a CSV file
#'
#' Reads one series of rain, evaporation or flow from the layouts hydrometric exports use:
#'
#' - **Split date columns**: year, month and day columns, with hour, minute and second if
#'   present, in any of their usual spellings (`hour` or `hours`, `min` or `minute`).
#' - **One time column**, or a date column and a time column side by side, in any of the
#'   common formats (`2021-03-01 09:15`, `01/03/2021 09:15`, ISO 8601 and others). A time with
#'   an offset, such as `2021-07-01T09:15:00+01:00`, is turned into UTC.
#'
#' - **WISKI's own CSV export**, with its lines of station details above the headings. The value is
#'   the column headed `Value`, and commas in the remarks do no harm.
#'
#' Otherwise the value is the last numeric column unless named. Times are read in `tz` and returned
#' in UTC. Rows whose time cannot be read are dropped, and a file whose timestamps repeat is
#' refused: repeats mean a time column was missed, and keeping one value per time would
#' calibrate on a fraction of the record.
#'
#' @param file Path of the CSV file.
#' @param value_col Name of the value column; by default the last numeric column, or `Value` in a
#'   WISKI export.
#' @param time_col Name of the time column, or of a date and a time column; by default found.
#' @param time_formats Formats to try, in order; the first that reads 99% of the times is used.
#' @param tz Time zone of the times in the file. EA telemetry is in GMT all year: `"UTC"`.
#' @param na_strings Strings read as missing.
#' @param parameter What the file holds: `"rainfall"`, `"flow"`, `"level"`, `"pe"`, or another
#'   quantity such as `"temperature"`. It is not guessed: left out, the result does not say.
#' @return A series object of the same classes `reach.io` returns, for the quantity and the
#'   file's middle step: [FlodeFlow_15min] for 15-minute flow, and [FlodeSeries] where no class
#'   is named for the two. Its `@readings` hold `dateTime` (POSIXct, UTC), `date`, `value`,
#'   `measure_notation` (the file's name) and, where the file has a column named `quality` (or
#'   `quality_code`, `flag`), `quality`. `@source` gives the file, the columns used and the step
#'   in minutes.
#' @examples
#' f <- tempfile(fileext = ".csv")
#' writeLines(c("year,month,day,hour,minute,flow", "2021,3,1,9,0,1.2", "2021,3,1,9,15,1.3"), f)
#' read_hydro_series(f, parameter = "flow")
#' @seealso [align_series()], [as_data_table()], `reach.hydro::check_inputs()`
#' @export
read_hydro_series <- function(file, value_col = NULL, time_col = NULL,
                              time_formats = .time_formats, tz = "UTC",
                              na_strings = c("", "NA", "NaN", "-", "---", "-9999"),
                              parameter = NULL) {
  .check(is.character(file) && length(file) == 1L && file.exists(file),
         paste("File not found:", file))
  .check(is.null(parameter) || (is.character(parameter) && length(parameter) == 1L),
         "parameter must be one string, such as \"flow\"")
  wiski <- .wiski_header(file)
  d <- if (length(wiski)) {
    .read_wiski_csv(file, wiski, na_strings)
  } else {
    data.table::fread(file, na.strings = na_strings)
  }
  lower <- tolower(names(d))
  split <- vapply(.time_parts, function(v) any(v %in% lower), logical(1))
  read <- if (is.null(time_col) && all(split[c("year", "month", "day")])) {
    .read_split_time(d, lower, tz)
  } else {
    .read_time_column(d, lower, time_col, time_formats, tz, basename(file))
  }
  numeric <- names(d)[vapply(d, is.numeric, logical(1)) & !names(d) %in% read$columns]
  if (length(wiski)) value_col <- value_col %||% grep("^value", names(d), TRUE, value = TRUE)[1]
  value_col <- value_col %||% utils::tail(numeric, 1)
  .check(length(value_col) == 1L && value_col %in% names(d),
         paste("No value column in", basename(file), "; name it with value_col"))
  out <- data.frame(time = read$time, value = as.numeric(d[[value_col]]))
  # A quality code column, such as the EA's Good, Suspect and Estimated, is kept beside the
  # values, so a calibration can leave flagged steps out if asked.
  quality_col <- names(d)[lower %in% c("quality", "quality_code", "qualitycode", "flag")][1]
  if (!is.na(quality_col)) out$quality <- as.character(d[[quality_col]])
  out <- out[!is.na(out$time), ]
  repeats <- sum(duplicated(out$time))
  .check(repeats <= 0.01 * nrow(out), sprintf(paste0(
    "%s: %d of %d timestamps repeat, so its times were not read right (columns used: %s). ",
    "Name the time column with time_col"
  ), basename(file), repeats, nrow(out), paste(read$columns, collapse = ", ")))
  out <- out[!duplicated(out$time), ]
  out <- out[order(out$time), ]
  step <- if (nrow(out) > 1L) as.numeric(stats::median(diff(out$time)), units = "mins") else NA
  source <- list(file = normalizePath(file, winslash = "/"),
                 time = paste(read$columns, collapse = " + "),
                 value = value_col, step_minutes = step)
  out$value <- .add_note(out$value, "read", sprintf(
    "%s: %d rows, %s to %s, step %g min, value column %s",
    basename(file), nrow(out), format(min(out$time), "%Y-%m-%d %H:%M"),
    format(max(out$time), "%Y-%m-%d %H:%M"), step, value_col
  ))
  names(out)[names(out) == "time"] <- "dateTime"
  hydro_series(out, parameter = parameter, measure_notation = basename(file), source = source)
}

# The line with the headings in a CSV that WISKI exports, below the station's details; none if the
# file is not one.
.wiski_header <- function(file, look = 60L) {
  top <- readLines(file, n = look, warn = FALSE)
  at <- grep("^\"?time ?stamp\"?,", top, ignore.case = TRUE, useBytes = TRUE)
  at[at > 1L][seq_len(min(1L, sum(at > 1L)))]
}

# A WISKI export's readings. Its remarks come last and can hold commas, so they are cut off. The
# units in the headings are not always UTF-8.
.read_wiski_csv <- function(file, header, na_strings) {
  lines <- iconv(readLines(file, warn = FALSE), "UTF-8", "UTF-8", sub = "?")
  heading <- trimws(gsub("\"", "", strsplit(lines[header], ",", fixed = TRUE)[[1L]]))
  body <- lines[-seq_len(header)]
  body <- body[nzchar(trimws(body))]
  .check(length(body) > 0L, paste(basename(file), "has headings but no readings"))
  if (tolower(utils::tail(heading, 1L)) == "remarks") {
    heading <- heading[-length(heading)]
    keep <- sprintf("^((?:[^,]*,){%d}[^,]*),.*$", length(heading) - 1L)
    body <- sub(keep, "\\1", body, perl = TRUE)
  }
  d <- data.table::fread(text = c(paste(heading, collapse = ","), body), na.strings = na_strings,
                         header = TRUE, sep = ",", fill = TRUE)
  # A value column with nothing but blanks is not read as numbers.
  value <- grep("^value", names(d), ignore.case = TRUE)[1L]
  if (!is.na(value) && is.logical(d[[value]])) d[[value]] <- as.numeric(d[[value]])
  d
}

# Times read in a zone, as the same clock readings in UTC (the series is kept in UTC, a time
# zone's clock shift is not applied). Read in UTC already, they are only cut to whole seconds,
# which is all the text round trip did, without the cost of writing and reading 280,000 stamps.
.as_utc_clock <- function(t, tz) {
  if (tz %in% c("UTC", "GMT")) {
    as.POSIXct(floor(as.numeric(t)), origin = "1970-01-01", tz = "UTC")
  } else {
    as.POSIXct(format(t, tz = "UTC", usetz = FALSE), tz = "UTC")
  }
}

# Times from year, month, day (and hour, minute, second) columns.
.read_split_time <- function(d, lower, tz) {
  part <- function(p) {
    hit <- which(lower %in% .time_parts[[p]])
    if (length(hit)) as.numeric(d[[hit[1]]]) else 0
  }
  time <- ISOdatetime(part("year"), part("month"), part("day"), part("hour"), part("minute"),
                      part("second"), tz = tz)
  list(time = .as_utc_clock(time, tz), columns = names(d)[lower %in% unlist(.time_parts)])
}

# Times from one column, or a date column and a time column, tried against each format.
.read_time_column <- function(d, lower, time_col, formats, tz, file) {
  if (is.null(time_col)) {
    hit <- names(d)[grepl("time|date", lower)]
    time_col <- if (length(hit)) hit[seq_len(min(2L, length(hit)))] else names(d)[1]
  }
  .check(all(time_col %in% names(d)), paste("No column", toString(time_col), "in", file))
  # fread may have parsed the times already; as text with the time kept (as.character() drops
  # a midnight time).
  text <- function(x) {
    if (inherits(x, "POSIXct")) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC") else as.character(x)
  }
  pair <- length(time_col) == 2L && !all(grepl(":", utils::head(text(d[[time_col[1]]]), 5)))
  if (!pair) time_col <- time_col[1]
  stamp <- if (pair) paste(text(d[[time_col[1]]]), text(d[[time_col[2]]])) else
    text(d[[time_col]])
  split <- .split_offset(stamp)
  for (f in formats) {
    t <- .read_stamps(split$text, f, tz)
    if (mean(!is.na(t)) > 0.99) {
      time <- .as_utc_clock(t, tz)
      # A stamp that gives its own offset needs no time zone.
      if (any(split$has)) {
        time[split$has] <- (.read_stamps(split$text, f, "UTC") - split$offset)[split$has]
      }
      return(list(time = time, columns = time_col))
    }
  }
  stop(sprintf("Cannot read the times in %s, for example '%s'. Add their format to time_formats",
               file, stamp[1]), call. = FALSE)
}

# ---- Aligning ----------------------------------------------------------------------------

#' Put several series on one regular time step
#'
#' Builds a regular time grid over the period every series covers and places each series on
#' it. A step with no reading becomes missing; nothing is interpolated here (see
#' [fill_gaps()]). A series recorded at a coarser step than the grid leaves the steps between
#' its readings missing, and a note says so.
#'
#' @param ... Named series: objects such as [read_hydro_series()] and `reach.io` return, or data
#'   frames with `time` and `value` columns.
#' @param dt Grid step in hours; by default the finest median step of the series.
#' @param start,end Optional limits of the grid (times); by default the period all series share.
#' @return A data frame of `time` and one column per series, each noted.
#' @examples
#' t <- seq(as.POSIXct("2021-01-01", tz = "UTC"), by = 900, length.out = 8)
#' rain <- data.frame(time = t, value = c(0, 0.2, 0.4, 0, 0, 0, 0.1, 0))
#' flow <- data.frame(time = t[-3], value = c(1, 1.1, 1.3, 1.2, 1.1, 1.05, 1))
#' align_series(rain = rain, flow = flow)
#' @seealso [read_hydro_series()], [fill_gaps()], `reach.hydro::check_inputs()`
#' @export
align_series <- function(..., dt = NULL, start = NULL, end = NULL) {
  series <- list(...)
  .check(length(series) > 0 && !is.null(names(series)) && all(nzchar(names(series))),
         "Give the series as name = series")
  series <- lapply(series, function(s) {
    if (.is_series(s)) list(time = s@readings$dateTime, value = s@readings$value) else s
  })
  for (s in series) {
    .check(is.list(s) && all(c("time", "value") %in% names(s)) &&
             inherits(s$time, "POSIXt"), "Each series needs a POSIXct time column and value")
  }
  steps <- vapply(series, function(s) {
    as.numeric(stats::median(diff(sort(s$time))), units = "hours")
  }, numeric(1))
  dt <- dt %||% min(steps)
  .check(.scalar(dt, 0, strict = TRUE), "dt must be a positive number of hours")
  first <- if (is.null(start)) max(do.call(c, lapply(series, function(s) min(s$time)))) else
    as.POSIXct(start, tz = "UTC")
  last <- if (is.null(end)) min(do.call(c, lapply(series, function(s) max(s$time)))) else
    as.POSIXct(end, tz = "UTC")
  .check(first < last, "The series share no period")
  grid <- seq(first, last, by = dt * 3600)
  out <- data.frame(time = grid)
  for (name in names(series)) {
    s <- series[[name]]
    v <- s$value[!duplicated(s$time)][match(grid, s$time[!duplicated(s$time)])]
    attr(v, "pdm_prep") <- attr(s$value, "pdm_prep")
    detail <- sprintf("on a %g h grid, %s to %s: %d of %d steps missing", dt,
                      format(first, "%Y-%m-%d %H:%M"), format(last, "%Y-%m-%d %H:%M"),
                      sum(!is.finite(v)), length(v))
    if (abs(steps[[name]] - dt) > 1e-9) {
      detail <- paste0(detail, sprintf("; recorded every %g h, so steps between are missing",
                                       steps[[name]]))
    }
    out[[name]] <- .add_note(v, "aligned", detail)
  }
  out
}

# ---- Units -------------------------------------------------------------------------------

# Depth units are converted with the step length; flow units by a fixed factor to m3/s.
.depth_units <- c("mm_per_step", "mm_per_hour", "mm_per_day", "m_per_step")
.flow_factors <- c(m3s = 1, ls = 1e-3, mld = 1 / 86.4)

# Plausible annual totals, mm, for the unit guess: wide enough for the British Isles.
.plausible <- list(rain = c(400, 4000), pet = c(250, 1200))

#' Convert rain, evaporation or flow to the units the models use
#'
#' The models take rain and potential evaporation as depths in mm per time step, and flow in
#' m3/s. `convert_units()` converts from the usual alternatives:
#'
#' | Quantity | Units accepted |
#' |---|---|
#' | `rain`, `pet` | `mm_per_step`, `mm_per_hour` (an intensity), `mm_per_day`, `m_per_step` |
#' | `flow` | `m3s`, `ls` (litres a second), `mld` (megalitres a day) |
#'
#' With `from = "auto"`, the unit is worked out: for rain and evaporation, the annual total
#' each depth unit implies is compared with a plausible range, and exactly one must fit; for
#' flow, a mean above 200 is read as litres a second, as no river in Great Britain averages 200
#' m3/s. From 100 to 200 it is read as m3/s with a warning, as it could be either. The guess is
#' noted, with the totals it
#' was based on, so a reviewer can check it. Prefer naming the unit when you know it.
#'
#' @param x Numeric series.
#' @param from Units of `x`, or `"auto"`.
#' @param dt Time step in hours.
#' @param quantity `rain`, `pet` or `flow`.
#' @param plausible For `"auto"` with rain or evaporation: the plausible annual total, mm.
#' @return `x` converted, noted.
#' @examples
#' convert_units(c(0, 2, 4), "mm_per_hour", dt = 0.25, quantity = "rain")
#' convert_units(c(1200, 1500), "ls", dt = 0.25, quantity = "flow")
#' @seealso [fill_gaps()], `reach.hydro::check_inputs()`
#' @export
convert_units <- function(x, from, dt, quantity = c("rain", "pet", "flow"), plausible = NULL) {
  quantity <- match.arg(quantity)
  .check(is.numeric(x), "x must be numeric")
  .check(.scalar(dt, 0, strict = TRUE), "dt must be a positive number of hours")
  kind <- if (quantity == "flow") "flow" else "depth"
  units <- if (kind == "flow") names(.flow_factors) else .depth_units
  .check(is.character(from) && length(from) == 1L && from %in% c(units, "auto"),
         paste("from must be one of", paste(c(units, "auto"), collapse = ", "), "for", quantity))
  guessed <- ""
  if (from == "auto") {
    guess <- .guess_units(x, dt, quantity, plausible %||% .plausible[[quantity]])
    from <- guess$unit
    guessed <- paste0(" (worked out: ", guess$why, ")")
  }
  factor <- if (kind == "flow") .flow_factors[[from]] else
    c(mm_per_step = 1, mm_per_hour = dt, mm_per_day = dt / 24, m_per_step = 1000)[[from]]
  target <- if (kind == "flow") "m3/s" else "mm per step"
  detail <- if (factor == 1) sprintf("%s already in %s%s", quantity, target, guessed) else
    sprintf("%s from %s to %s (x %.6g)%s", quantity, from, target, factor, guessed)
  .add_note(x * factor, "units", detail)
}

.guess_units <- function(x, dt, quantity, plausible) {
  if (quantity == "flow") {
    m <- mean(x, na.rm = TRUE)
    if (is.finite(m) && m > 100 && m <= 200) {
      warning(sprintf(paste("The flow averages %.3g. It is read as m3/s, as a large river's.",
                            "If it is litres a second, divide it by 1000 first, or name the unit",
                            "with from = \"ls\"."), m), call. = FALSE)
    }
    large <- isTRUE(m > 200)
    return(list(unit = if (large) "ls" else "m3s",
                why = sprintf("mean %.3g, %s 200", m, if (large) "above" else "not above")))
  }
  per_step <- mean(x, na.rm = TRUE) * 8766 / dt
  factor <- c(mm_per_step = 1, mm_per_hour = dt, mm_per_day = dt / 24)
  totals <- per_step * factor
  fits <- names(factor)[totals >= plausible[1] & totals <= plausible[2]]
  .check(length(fits) == 1L, sprintf(paste0(
    "Cannot tell the %s units: %s mm a year as %s; plausible is %g to %g. Name them with from"
  ), quantity, paste(round(totals), collapse = ", "), paste(names(factor), collapse = ", "),
  plausible[1], plausible[2]))
  list(unit = fits, why = sprintf("%.0f mm a year as %s", totals[[fits]], fits))
}

# ---- Gaps and negatives ------------------------------------------------------------------

#' Fill gaps in rain or evaporation
#'
#' The model cannot run through a gap in its inputs, so rain and evaporation must be complete
#' before registration. Flow need not be: missing flow is simply left out of scoring, so never
#' fill flow for scoring.
#'
#' | `rule` | Does |
#' |---|---|
#' | `stop` | refuses, listing the five longest gaps, so you infill them yourself |
#' | `zero` | sets missing steps to zero, for rain where a gap is known to be dry |
#' | `interpolate` | joins the values either side; gaps over `max_gap_h` stay missing |
#' | `none` | leaves gaps, and notes how many there are |
#'
#' The rule, the number of steps filled and the longest gap are noted, and reach the
#' calibration log through `reach.hydro::register_data()`.
#'
#' @param x Numeric series on a regular step.
#' @param rule One of the rules above.
#' @param time Optional times of `x`, to name the gaps by date.
#' @param label Name of the series in messages and notes.
#' @param max_gap_h For `interpolate`: longest gap to fill, in hours, with `dt`.
#' @param dt Time step in hours, for `max_gap_h`.
#' @return `x` with gaps filled, noted.
#' @examples
#' fill_gaps(c(0.1, NA, NA, 0.4), "interpolate", label = "pet")
#' @seealso [zero_negatives()], [preparation_notes()]
#' @export
fill_gaps <- function(x, rule = c("stop", "zero", "interpolate", "none"), time = NULL,
                      label = "series", max_gap_h = Inf, dt = 1) {
  rule <- match.arg(rule)
  .check(is.numeric(x), "x must be numeric")
  missing <- which(!is.finite(x))
  if (!length(missing)) return(.add_note(x, "gaps", paste(label, "had no gaps")))
  runs <- split(missing, cumsum(c(1, diff(missing) != 1)))
  where <- function(r) {
    at <- if (is.null(time)) paste("row", r[1]) else format(time[r[1]], "%Y-%m-%d %H:%M")
    sprintf("%s for %d steps", at, length(r))
  }
  longest <- runs[order(-lengths(runs))][seq_len(min(5L, length(runs)))]
  if (rule == "stop") {
    stop(sprintf("%d missing %s values; longest gaps from %s. Infill them, or choose a rule",
                 length(missing), label, paste(vapply(longest, where, ""), collapse = "; ")),
         call. = FALSE)
  }
  filled <- 0L
  if (rule == "zero") {
    x[missing] <- 0
    filled <- length(missing)
  } else if (rule == "interpolate") {
    ok <- which(is.finite(x))
    .check(length(ok) >= 2L, paste(label, "has too few values to interpolate"))
    short <- unlist(runs[lengths(runs) * dt <= max_gap_h])
    if (length(short)) {
      x[short] <- stats::approx(ok, x[ok], short, rule = 2)$y
      filled <- length(short)
    }
  }
  .add_note(x, "gaps", sprintf(
    "%s: %d missing steps in %d gap%s, longest %s; %s, %d filled, %d left missing",
    label, length(missing), length(runs), if (length(runs) == 1L) "" else "s",
    where(longest[[1]]), rule, filled,
    length(missing) - filled
  ))
}

#' Set negative values to zero
#'
#' Negative rain is a data error. Negative evaporation is not always one (MOSES PE goes slightly
#' negative when condensation exceeds evaporation, and the models take it as it is), so use this on
#' evaporation only if your source should never be negative. The count, smallest value and
#' total are noted.
#'
#' @param x Numeric series.
#' @param label Name of the series in the note.
#' @return `x` with negative values set to zero, noted.
#' @examples
#' zero_negatives(c(0.2, -0.01, 0.5), label = "rain")
#' @seealso [fill_gaps()], [preparation_notes()]
#' @export
zero_negatives <- function(x, label = "series") {
  .check(is.numeric(x), "x must be numeric")
  bad <- which(is.finite(x) & x < 0)
  if (!length(bad)) return(x)
  detail <- sprintf("%s: %d negative values (smallest %.4g, total %.4g) set to zero", label,
                    length(bad), min(x[bad]), sum(x[bad]))
  x[bad] <- 0
  .add_note(x, "negatives", detail)
}
