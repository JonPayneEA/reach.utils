# A settings file in the shape of site.yml: groups, comments, and a block of several lines.
settings_file <- function() {
  file <- tempfile(fileext = ".yml")
  writeLines(c("# My River", "data:", "  step_hours: 0.25   # 15 minutes", "  # rain: not given",
               "", "gauges:", "  - {name: a, x: 1}", "  - {name: b, x: 2}", "effort: standard"),
             file)
  file
}

test_that("a setting is replaced in its line, and every other line is left alone", {
  file <- settings_file()
  before <- readLines(file)
  expect_identical(set_yaml_setting(file, "step_hours", 1), file)
  expect_identical(readLines(file), replace(before, 3, "  step_hours: 1"))
  # Set again, there is still one line.
  set_yaml_setting(file, "step_hours", 0.5)
  expect_identical(readLines(file), replace(before, 3, "  step_hours: 0.5"))
})

test_that("a value given over several lines is replaced whole", {
  file <- settings_file()
  before <- readLines(file)
  set_yaml_setting(file, "gauges", NULL)
  expect_identical(readLines(file), c(before[1:5], "gauges: null", before[9]))
})

test_that("a setting the file leaves out goes at the end of its group, or of the file", {
  file <- settings_file()
  before <- readLines(file)
  set_yaml_setting(file, "rain", "rain.csv", group = "data")
  expect_identical(readLines(file), append(before, "  rain: \"rain.csv\"", after = 4))
  set_yaml_setting(file, "cores", 3L)
  expect_identical(tail(readLines(file), 3), c("effort: standard", "", "cores: 3"))
  expect_error(set_yaml_setting(file, "name", "x", group = "site"), "no site: group")
})

test_that("each kind of value reads back as it was given", {
  file <- settings_file()
  back <- function(value) {
    set_yaml_setting(file, "effort", value)
    yaml::read_yaml(file)$effort
  }
  for (value in list(52.3, "quick", TRUE, FALSE, "0123", "say \"when\"", c("a", "b"),
                     c(1.5, 2.5))) {
    expect_equal(back(value), value)
  }
  expect_null(back(NULL))
  expect_null(back(NA))
  blocks <- list(c("2016-10-01", "2018-09-30"), c("2019-10-01", "2021-09-30"))
  expect_equal(back(blocks), blocks)
  expect_error(back(list(list("a", "b"))), "list of vectors")
  expect_error(back(mean), "must be a number, text")
})

# Regression: a backslash was written as it stood, so C:\data left the file unreadable and
# C:\new read back with a line break in it.
test_that("a Windows path reads back as it was given", {
  file <- settings_file()
  for (path in c("C:\\data\\boundary.shp", "C:\\new\\x01.shp", "\\\\server\\share\\")) {
    set_yaml_setting(file, "effort", path)
    expect_identical(yaml::read_yaml(file)$effort, path)
  }
})

# Regression: the changed line was written back, not the file as it was.
test_that("a change that would leave the file unreadable is put back", {
  # A list written without an indent is not seen as part of its setting, so replacing the first
  # line alone would leave the list's lines belonging to nothing.
  file <- tempfile(fileext = ".yml")
  before <- c("gauge_ids:", "- 254336TP", "- SS92F014", "area_km2: 60")
  writeLines(before, file)
  expect_error(set_yaml_setting(file, "gauge_ids", "a"), "unreadable, so it is unchanged")
  expect_identical(readLines(file), before)
})

test_that("a file that is not there, or no key, is refused", {
  expect_error(set_yaml_setting(tempfile(), "a", 1), "settings file that exists")
  expect_error(set_yaml_setting(settings_file(), "", 1), "one setting's name")
})

test_that("a list of named entries is written as one, and reads back the same", {
  file <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("rain_gauges:", "  gauges:", "    - {name: old, file: old.csv, x: null, y: null}",
               "effort: quick"), file)
  gauges <- list(list(name = "Hill \"Farm\"", file = "a.csv", x = 401000, y = 200500.5),
                 list(name = "no", file = "b.csv", x = NA, y = NULL))
  set_yaml_setting(file, "gauges", gauges)
  written <- paste0("  gauges: [{name: \"Hill \\\"Farm\\\"\", file: \"a.csv\", ",
                    "x: 401000, y: 200500.5}, ",
                    "{name: \"no\", file: \"b.csv\", x: null, y: null}]")
  expect_identical(readLines(file)[-1], c(written, "effort: quick"))
  back <- read_flat_yaml(file, c("gauges", "effort"), "rain.yml")
  expect_identical(back$gauges[[1]], list(name = "Hill \"Farm\"", file = "a.csv", x = 401000L,
                                          y = 200500.5))
  expect_identical(back$gauges[[2]]$name, "no")
  expect_error(set_yaml_setting(file, "gauges", list(list("a"))), "named lists")
  expect_error(set_yaml_setting(file, "gauges", list(list(a = list(1)))), "named lists")
})
