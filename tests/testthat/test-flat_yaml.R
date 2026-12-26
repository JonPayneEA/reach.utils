write_yml <- function(...) {
  file <- tempfile(fileext = ".yml")
  writeLines(c(...), file)
  file
}

test_that("read_flat_yaml() takes a key at the top or in a group, and keeps y as text", {
  file <- write_yml("site:", "  area_km2: 60", "step_hours: 1", "report: yes",
                    "gauges:", "  - {name: a, x: 1, y: 2}")
  s <- read_flat_yaml(file, c("area_km2", "step_hours", "report", "gauges"), "site.yml")
  expect_identical(names(s), c("area_km2", "step_hours", "report", "gauges"))
  expect_equal(s$area_km2, 60)
  expect_true(s$report)
  expect_equal(s$gauges[[1]]$y, 2)
  expect_identical(read_flat_yaml(write_yml("# nothing set"), "a", "site.yml"), list())
})

test_that("read_flat_yaml() names a key it does not know and one given twice", {
  expect_error(read_flat_yaml(write_yml("site:", "  aera: 60"), "area", "site.yml", "the test"),
               "Settings the test does not know: site: aera. Check the spelling against site.yml")
  expect_error(read_flat_yaml(write_yml("area: 1", "site:", "  area: 2"), "area", "site.yml"),
               "given twice: area")
  expect_error(read_flat_yaml(write_yml("- 1"), "area", "site.yml"), "must hold keys and values")
})
