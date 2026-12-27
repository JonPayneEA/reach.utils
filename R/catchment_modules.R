# A catchment's folder holds one folder a module, in the order the evidence flows in. One not run
# is absent.
.modules <- c("1_rain", "2_rating", "3_checks", "4_calibration", "5_diagnostics",
              "6_uncertainty", "7_postprocessing")

#' Write what a module leaves in a catchment's folder
#'
#' A catchment's work is split into modules, each with its own numbered folder. A module ends by
#' writing `handoff.yml`, which is all a later module reads of it, with its report, its summary
#' and the settings it used. These functions write them the same way whichever package the module
#' is in, so [catchment_status()] can say what has been run and what is out of date.
#'
#' * `module_record()` is a module's record of its run: its name, when it ran, with which version
#'   of its package, its headline, and the checksum of every earlier hand-off it read.
#' * `module_handoff()` is the opening of `handoff.yml`: that record, then what made it and when.
#'   The module adds what it hands on after these: `c(module_handoff(...), list(...))`.
#' * `module_finish()` writes the files, each only when given, then `index.md` again.
#' * `settings_for_yaml()` makes a list of settings ready for YAML: a data frame of up to 50 rows
#'   becomes a list of its rows, a longer one a note of its size, and a named vector a map.
#' * `module_catchment()` finds the catchment's folder from the module's own.
#' * `module_file()` says where a file goes in the module's folder: tables (`.csv`) in `tables/`,
#'   plots (`.png`) in `plots/`, files kept between runs in `cache/`, the rest at the top. It makes
#'   the folders it needs.
#'
#' @param module The module's name, such as `"1_rain"`: the name of its folder.
#' @param headline What it found, in one line, for `index.md`.
#' @param package The package the module is in, whose version is recorded.
#' @param catchment The catchment's folder, where the modules it read are.
#' @param read The names of the modules whose hand-offs it read.
#' @param fun The function that ran, as the file should say it: `"compare_rain()"`.
#' @param folder The module's own folder.
#' @param handoff The hand-off, a list, for `handoff.yml`.
#' @param blocks,title The report's blocks and title, for [write_report()], which writes
#'   `report.html`, its Markdown copy and `summary.md`.
#' @param used The settings used, a list, for `settings_used.yml`, put through
#'   `settings_for_yaml()`.
#' @param x A list of settings.
#' @param name File names, without a folder.
#' @param cache The names, of any extension, of files the module keeps between runs. One an
#'   earlier version left at the top of the folder is moved into `cache/`, unless it is there
#'   already.
#' @param status_folder The catchment's folder, to write its `index.md` again.
#' @return `module_record()` and `module_handoff()`: a list. `module_finish()`: the report file,
#'   or `NULL` without one, invisibly. `settings_for_yaml()`: a list.
#'   `module_catchment()`: the catchment's folder, or `NULL`
#'   when `folder` is not that module's folder. `module_file()`: a path for each of `name`.
#' @seealso [catchment_status()], [write_report()]
#' @name module_output
#' @examples
#' catchment <- file.path(tempdir(), "module_example")
#' folder <- file.path(catchment, "1_rain")
#' dir.create(folder, recursive = TRUE)
#' handoff <- c(module_handoff("1_rain", "thiessen recommended", "compare_rain()", "reach.utils"),
#'              list(series = "thiessen"))
#' module_finish(folder, handoff, used = list(area_km2 = 60),
#'               status_folder = module_catchment(folder, "1_rain"))
#' list.files(catchment, recursive = TRUE)
#' module_file(folder, c("rain_ranking.csv", "gauge_map.png", "handoff.yml"))
NULL

#' @rdname module_output
#' @export
module_record <- function(module, headline, package, catchment = NULL, read = character(0)) {
  sums <- if (!is.null(catchment) && length(read)) .handoff_checksums(catchment, read)
  version <- stats::setNames(list(as.character(utils::packageVersion(package))), package)
  c(list(name = module, run = format(Sys.time(), "%Y-%m-%d %H:%M", tz = "UTC")),
    version,
    list(headline = as.character(headline)),
    if (length(sums)) list(read = as.list(sums)))
}

#' @rdname module_output
#' @export
module_handoff <- function(module, headline, fun, package, catchment = NULL,
                           read = character(0)) {
  list(module = module_record(module, headline, package, catchment, read),
       made_by = sprintf("%s, %s %s", fun, package, utils::packageVersion(package)),
       made_on = format(Sys.Date()))
}

#' @rdname module_output
#' @export
module_finish <- function(folder, handoff = NULL, blocks = NULL, title = NULL, used = NULL,
                          status_folder = NULL) {
  if (!is.null(handoff)) {
    yaml::write_yaml(handoff, file.path(folder, "handoff.yml"), precision = 15)
  }
  report_file <- if (!is.null(blocks)) {
    write_report(blocks, folder, title, summary = "summary.md")
  }
  if (!is.null(used)) {
    yaml::write_yaml(settings_for_yaml(used), file.path(folder, "settings_used.yml"))
  }
  if (!is.null(status_folder)) catchment_status(status_folder)
  invisible(report_file)
}

#' @rdname module_output
#' @export
module_catchment <- function(folder, module) {
  if (identical(basename(folder), module)) dirname(folder)
}

#' @rdname module_output
#' @export
module_file <- function(folder, name, cache = character(0)) {
  sub <- ifelse(name %in% cache, "cache",
                ifelse(grepl("\\.csv$", name), "tables",
                       ifelse(grepl("\\.png$", name), "plots", "")))
  path <- ifelse(nzchar(sub), file.path(folder, sub, name), file.path(folder, name))
  for (d in unique(dirname(path[nzchar(sub)]))) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  old <- file.path(folder, name)
  move <- sub == "cache" & file.exists(old) & !file.exists(path)
  if (any(move)) file.rename(old[move], path[move])
  path
}

#' @rdname module_output
#' @export
settings_for_yaml <- function(x) {
  lapply(x, function(v) {
    if (is.data.frame(v) && nrow(v) <= 50L) {
      lapply(seq_len(nrow(v)), function(i) as.list(v[i, , drop = FALSE]))
    } else if (is.data.frame(v)) {
      sprintf("(a data frame given in R, %d rows)", nrow(v))
    } else if (!is.null(names(v)) && is.atomic(v)) {
      as.list(v)
    } else {
      v
    }
  })
}

# The checksums of the named modules' hand-offs in a catchment folder, those that exist.
.handoff_checksums <- function(catchment, modules) {
  files <- file.path(catchment, modules, "handoff.yml")
  have <- file.exists(files)
  stats::setNames(unname(tools::md5sum(files[have])), modules[have])
}

#' What has been run in a catchment's folder
#'
#' Reads each module's `handoff.yml` in a catchment folder made by
#' `flode::new_catchment()`: when it ran, with which package, and its headline. A
#' module is out of date when an earlier module it read has been run again since: each module
#' records the checksum of every hand-off it read, and one that no longer matches marks it.
#' Nothing is rerun; the status says what to rerun. A rerun upstream that changed nothing
#' material still marks the later module, which errs on the safe side.
#'
#' Each module calls it when it writes into a catchment's folder, so `index.md` is always
#' current; call it to see the status, or after moving a folder.
#'
#' @param folder The catchment's folder.
#' @param write Write `index.md` in the folder.
#' @return A `pdm_catchment_status` data frame, one row a module: `module`, `run` (the time,
#'   UTC, or `NA`), `made_with` (the package that ran it and its version, such as
#'   `"reach.forcing 0.3.0"`), `headline` and `status` ("ok", "not run" or "out of date: ...");
#'   with the attributes `name` (the site's name from `site.yml`, else the folder's) and
#'   `start` (the report to read first: the latest run, or the later step where two finished in
#'   the same minute). Printed as `index.md` reads.
#' @seealso [module_output], which writes what this reads
#' @export
#' @examples
#' folder <- file.path(tempdir(), "status_example")
#' dir.create(file.path(folder, "1_rain"), recursive = TRUE)
#' handoff <- module_handoff("1_rain", "thiessen recommended", "compare_rain()", "reach.utils")
#' module_finish(file.path(folder, "1_rain"), handoff)
#' catchment_status(folder, write = FALSE)
catchment_status <- function(folder, write = TRUE) {
  if (!(is.character(folder) && length(folder) == 1 && dir.exists(folder))) {
    cli::cli_abort("{.arg folder} must be a catchment's folder that exists")
  }
  if (!(isTRUE(write) || isFALSE(write))) cli::cli_abort("{.arg write} must be TRUE or FALSE")
  first <- function(x, otherwise) if (length(x)) as.character(x) else otherwise
  rows <- lapply(.modules, function(m) {
    file <- file.path(folder, m, "handoff.yml")
    if (!file.exists(file)) {
      return(data.frame(module = m, run = NA_character_, made_with = NA_character_,
                        headline = "", status = "not run"))
    }
    record <- tryCatch(yaml::read_yaml(file)$module, error = function(e) NULL)
    read <- unlist(record$read)
    # The record names its package: reach.hydro: 0.80.0, reach.rate: 0.3.0.
    package <- grep("^reach\\.", names(record), value = TRUE)
    now <- .handoff_checksums(folder, names(read))
    changed <- names(read)[is.na(now[names(read)]) | now[names(read)] != read]
    data.frame(module = m,
               run = first(record$run, format(file.mtime(file), "%Y-%m-%d %H:%M", tz = "UTC")),
               made_with = first(if (length(package)) paste(package[1], record[[package[1]]]),
                                 NA_character_),
               headline = first(record$headline, ""),
               status = if (length(changed)) {
                 paste0("out of date: ", paste(changed, collapse = ", "), " run again since")
               } else {
                 "ok"
               })
  })
  status <- do.call(rbind, rows)
  site_file <- file.path(folder, "site.yml")
  name <- if (file.exists(site_file)) {
    tryCatch(as.character(yaml::read_yaml(site_file)$site$name),
             error = function(e) character(0))
  }
  if (!length(name) || !nzchar(name)) name <- basename(normalizePath(folder))
  ran <- which(!is.na(status$run))
  start <- if (length(ran)) {
    # Run times are to the minute, so steps can tie: the later step is the one to read.
    times <- as.numeric(as.POSIXct(status$run[ran], tz = "UTC"))
    latest <- ran[max(which(times == max(times)))]
    report <- file.path(status$module[latest], "report.html")
    if (file.exists(file.path(folder, report))) {
      report
    } else {
      file.path(status$module[latest], "handoff.yml")
    }
  }
  out <- structure(status, name = name, start = start,
                   class = c("pdm_catchment_status", "data.frame"))
  if (write) writeLines(.catchment_index(out), file.path(folder, "index.md"))
  out
}

# index.md: a title, the modules as a table, and where to start reading.
.catchment_index <- function(x) {
  cell <- function(v) ifelse(is.na(v) | !nzchar(v), "", gsub("|", "/", v, fixed = TRUE))
  c(paste("#", attr(x, "name")),
    "",
    sprintf("Written by catchment_status(), reach.utils %s, %s UTC.",
            utils::packageVersion("reach.utils"),
            format(Sys.time(), "%Y-%m-%d %H:%M", tz = "UTC")),
    "",
    "| Module | Run (UTC) | Headline | Status |",
    "|---|---|---|---|",
    sprintf("| %s | %s | %s | %s |", x$module, ifelse(is.na(x$run), "not run", x$run),
            cell(x$headline), x$status),
    "",
    .catchment_start(x))
}

# Where to start reading, or what to run first.
.catchment_start <- function(x) {
  start <- attr(x, "start")
  if (is.null(start)) {
    "Nothing run yet. Start with compare_rain() on this folder."
  } else {
    paste0("Start with: ", start)
  }
}

#' @export
print.pdm_catchment_status <- function(x, ...) {
  cat(attr(x, "name"), "\n\n", sep = "")
  shown <- data.frame(Module = x$module, Run = ifelse(is.na(x$run), "not run", x$run),
                      Headline = x$headline, Status = x$status)
  print(shown, row.names = FALSE, right = FALSE)
  cat("\n", .catchment_start(x), "\n", sep = "")
  invisible(x)
}
