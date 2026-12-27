# A catchment folder with modules run by hand: `run_module()` writes one's hand-off.
run_module <- function(folder, module, headline = "done", read = character(0)) {
  dir.create(file.path(folder, module), recursive = TRUE, showWarnings = FALSE)
  module_finish(file.path(folder, module),
                module_handoff(module, headline, "run_test()", "reach.utils", folder, read))
}

test_that("catchment_status() lists every module, and marks one whose input was run again", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  dir.create(folder)
  # Nothing run: seven modules, each "not run", and nowhere to start.
  empty <- catchment_status(folder)
  expect_identical(empty$module, c("1_rain", "2_rating", "3_checks", "4_calibration",
                                   "5_diagnostics", "6_uncertainty", "7_postprocessing"))
  expect_identical(empty$status, rep("not run", 7))
  expect_null(attr(empty, "start"))
  expect_identical(attr(empty, "name"), basename(normalizePath(folder)))
  expect_output(print(empty), "Nothing run yet")
  # The rain module run: ok, with its headline. A later module records its hand-off's checksum.
  run_module(folder, "1_rain", "thiessen recommended")
  run_module(folder, "4_calibration", "NSE 0.86", read = "1_rain")
  status <- catchment_status(folder)
  expect_identical(status$status, c("ok", "not run", "not run", "ok", "not run", "not run",
                                    "not run"))
  expect_identical(status$headline[1], "thiessen recommended")
  # The rain module run again: its hand-off changes, so the calibration is out of date.
  run_module(folder, "1_rain", "multiquadric recommended")
  again <- catchment_status(folder)
  expect_identical(again$status[4], "out of date: 1_rain run again since")
  expect_identical(again$status[1], "ok")
  # index.md holds the same: one row a module, and where to start.
  index <- readLines(file.path(folder, "index.md"))
  expect_identical(sum(startsWith(index, "| ") & !startsWith(index, "| Module")), 7L)
  expect_true(any(grepl("out of date: 1_rain run again since", index, fixed = TRUE)))
  expect_true(any(startsWith(index, "Start with: ")))
  expect_output(print(again), "out of date: 1_rain run again since")
})

# Guards: run times are to the minute, and the first of a tie was taken
test_that("catchment_status() starts with the later step when run times tie", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  start_after <- function(...) {
    times <- c(...)
    for (m in names(times)) {
      dir.create(file.path(folder, m), recursive = TRUE, showWarnings = FALSE)
      yaml::write_yaml(list(module = list(name = m, run = times[[m]])),
                       file.path(folder, m, "handoff.yml"))
    }
    attr(catchment_status(folder, write = FALSE), "start")
  }
  expect_identical(start_after("3_checks" = "2026-01-01 09:59",
                               "4_calibration" = "2026-01-01 10:00",
                               "7_postprocessing" = "2026-01-01 10:00"),
                   "7_postprocessing/handoff.yml")
  # A step run again a minute later is the latest, wherever it comes in the order.
  expect_identical(start_after("4_calibration" = "2026-01-01 10:01"), "4_calibration/handoff.yml")
})

test_that("catchment_status() takes the site's name from site.yml, and writes only when asked", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  dir.create(folder)
  writeLines("site:\n  name: Practice Brook", file.path(folder, "site.yml"))
  expect_identical(attr(catchment_status(folder, write = FALSE), "name"), "Practice Brook")
  expect_false(file.exists(file.path(folder, "index.md")))
  expect_error(catchment_status(file.path(folder, "nowhere")), "catchment's folder that exists")
  expect_error(catchment_status(folder, write = NA), "TRUE or FALSE")
})

test_that("a module's record holds its package's version and what it read", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  run_module(folder, "1_rain")
  record <- module_record("4_calibration", "NSE 0.86", "reach.utils", folder,
                          read = c("1_rain", "2_rating"))
  expect_named(record, c("name", "run", "reach.utils", "headline", "read"))
  expect_identical(record$reach.utils, as.character(utils::packageVersion("reach.utils")))
  # 2_rating has not run, so there is nothing of it to record.
  sum <- unname(tools::md5sum(file.path(folder, "1_rain", "handoff.yml")))
  expect_identical(record$read, list("1_rain" = sum))
})

test_that("module_finish() writes only what it is given, and shortens large tables", {
  folder <- tempfile("module-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  dir.create(folder)
  small <- data.frame(name = c("x", "y"), file = c("x.csv", "y.csv"))
  module_finish(folder, used = list(gauges = small, gaugings = data.frame(a = seq_len(60)),
                                    k = c(a = 1, b = 2), n = 3))
  expect_identical(list.files(folder), "settings_used.yml")
  used <- yaml::read_yaml(file.path(folder, "settings_used.yml"))
  expect_length(used$gauges, 2)
  expect_equal(used$gauges[[2]]$file, "y.csv")
  expect_match(used$gaugings, "60 rows")
  expect_equal(used$k, list(a = 1, b = 2))
  h <- module_handoff("9_test", "a headline", "run_test()", "reach.utils")
  expect_equal(h$module$name, "9_test")
  expect_match(h$made_by, "^run_test\\(\\), reach.utils ")
  module_finish(folder, handoff = c(h, list(x = 1)))
  expect_equal(yaml::read_yaml(file.path(folder, "handoff.yml"))$x, 1)
})

test_that("module_finish() writes the report, and module_catchment() finds the catchment", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  own <- file.path(folder, "1_rain")
  dir.create(own, recursive = TRUE)
  expect_null(module_catchment("/a/b/other", "1_rain"))
  expect_equal(module_catchment("/a/b/1_rain", "1_rain"), "/a/b")
  blocks <- list(report_heading("Rain", 1), in_summary(report_text("Thiessen is best.")))
  module_finish(own, module_handoff("1_rain", "done", "f()", "reach.utils"), blocks, "Rain",
                status_folder = module_catchment(own, "1_rain"))
  expect_true(all(file.exists(file.path(own, c("report.html", "summary.md", "handoff.yml")))))
  expect_true("Start with: 1_rain/report.html" %in% readLines(file.path(folder, "index.md")))
})

test_that("module_file() puts tables, plots and kept files in their folders", {
  folder <- tempfile("module-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  names <- c("ranking.csv", "map.png", "downloads.csv", "cells.rds", "handoff.yml", "report.html")
  # By the rule: a kept file to cache/, whatever its extension; any other CSV to tables/; a PNG
  # to plots/; the rest at the top.
  expect_identical(module_file(folder, names, cache = c("downloads.csv", "cells.rds")),
                   file.path(folder, c("tables/ranking.csv", "plots/map.png",
                                       "cache/downloads.csv", "cache/cells.rds", "handoff.yml",
                                       "report.html")))
  expect_true(all(dir.exists(file.path(folder, c("tables", "plots", "cache")))))
})

test_that("module_file() moves a kept file left at the top, and never over one in cache/", {
  folder <- tempfile("module-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  dir.create(folder)
  top <- file.path(folder, "extract.csv")
  writeLines("kept", top)
  path <- module_file(folder, "extract.csv", cache = "extract.csv")
  expect_identical(readLines(path), "kept")
  expect_false(file.exists(top))
  writeLines("stale", top)
  module_file(folder, "extract.csv", cache = "extract.csv")
  expect_identical(readLines(path), "kept")
})

test_that("catchment_status() names the package that ran each module, whichever it is", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  record <- function(module, ...) {
    dir.create(file.path(folder, module), recursive = TRUE)
    yaml::write_yaml(list(module = list(name = module, run = "2026-01-01 00:00", ...)),
                     file.path(folder, module, "handoff.yml"))
  }
  record("1_rain", reach.forcing = "0.3.0", headline = "a")
  record("2_rating", reach.hydro = "0.80.0", headline = "b")
  record("3_checks", headline = "c")
  status <- catchment_status(folder, write = FALSE)
  expect_identical(status$made_with[1:4],
                   c("reach.forcing 0.3.0", "reach.hydro 0.80.0", NA, NA))
})
