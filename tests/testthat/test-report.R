test_that("write_report() writes every block, escaped, with figures and images embedded", {
  folder <- tempfile("report")
  png_file <- tempfile(fileext = ".png")
  grDevices::png(png_file, width = 200, height = 200)
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  grDevices::dev.off()
  blocks <- list(
    report_heading("A <title>", 1),
    report_text("Two", "words."),
    report_list(c("first", "second")),
    report_table(data.frame(series = c("a", "b"), ratio = c(0.5, 0.25)), caption = "Ratios"),
    report_alert("All well", TRUE),
    report_alert("Check this", FALSE),
    NULL,
    report_figure("drawn", function() plot(1:3), "A drawn figure", width = 3, height = 2),
    report_image(png_file, "An image on disk")
  )
  file <- write_report(blocks, folder, "A report")
  html <- paste(readLines(file), collapse = "\n")
  # The heading's markup is escaped, so it shows as text and cannot break the page.
  expect_match(html, "<h1 id=\"a-title\">A &lt;title&gt;</h1>", fixed = TRUE)
  expect_match(html, "<p>Two words.</p>", fixed = TRUE)
  expect_match(html, "<li>first</li><li>second</li>", fixed = TRUE)
  expect_match(html, "<caption>Ratios</caption>", fixed = TRUE)
  expect_match(html, "<td class=\"num\">0.25</td>", fixed = TRUE)
  expect_match(html, "alert ok\">All well", fixed = TRUE)
  expect_match(html, "alert bad\">Check this", fixed = TRUE)
  # Two images, both embedded: the drawn figure and the one already on disk.
  expect_identical(lengths(regmatches(html, gregexpr("data:image/png;base64,", html))), 2L)
  expect_true(file.exists(file.path(folder, "figures", "drawn.png")))
  md <- readLines(file.path(folder, "report.md"))
  expect_true(any(md == "| series | ratio |"))
  expect_true(any(grepl(sprintf("](%s)", basename(png_file)), md, fixed = TRUE)))
})

test_that("write_report() makes no figures folder when nothing is drawn, and checks blocks", {
  folder <- tempfile("report")
  write_report(list(report_text("Only text.")), folder, "Text")
  expect_false(dir.exists(file.path(folder, "figures")))
  expect_error(write_report(list(), folder, "Empty"), "list of report blocks")
  expect_error(report_image(file.path(tempdir(), "none.png"), "Missing"), "No image")
  expect_error(report_figure("a b", function() NULL, "Bad name"), "file name")
})

test_that("read_plot_notes() reads each note's description and its points", {
  script <- tempfile(fileext = ".R")
  writeLines(c("x <- 1",
               "# HOW TO READ one.png",
               "# What the plot shows,",
               "# over two lines.",
               "# Good: lines together.",
               "# Worry if: a line apart",
               "#   from the rest.",
               "png('one.png')",
               "  # HOW TO READ two.png",
               "  # Only a description.",
               "y <- 2"), script)
  notes <- read_plot_notes(script)
  expect_identical(names(notes), c("one.png", "two.png"))
  expect_identical(notes[["one.png"]]$text, "What the plot shows, over two lines.")
  # The indented line continues the point before it.
  expect_identical(notes[["one.png"]]$points,
                   c("Good: lines together.", "Worry if: a line apart from the rest."))
  expect_identical(notes[["two.png"]]$points, character(0))
})

test_that("the summary is the marked blocks of the report, under their headings", {
  blocks <- list(
    report_heading("Title", 1),
    in_summary(report_alert("Best: A.", TRUE)),
    report_heading("Section one"),
    report_text("Evidence only."),
    report_heading("Section two"),
    report_text("More evidence."),
    report_heading("Below two", 3),
    in_summary(report_list(c("Do this.", "Then that."))),
    report_heading("Section three"),
    in_summary(report_figure("p", function() plot(1), "A plot"))
  )
  folder <- tempfile("report")
  write_report(blocks, folder, "Title", summary = "summary.md")
  s <- readLines(file.path(folder, "summary.md"))
  # The title always; section one has nothing marked below it, so it is left out; section
  # two is kept for the list under its subsection; section three's figure stays in the report.
  expect_identical(s[s != ""], c("# Title", "> **Best: A.**", "## Section two",
                                 "### Below two", "- Do this.", "- Then that.",
                                 paste("The full report, with the evidence behind each line,",
                                       "every table and every plot: report.html (or",
                                       "report.md).")))
  # Every summary line is in the report.
  r <- readLines(file.path(folder, "report.md"))
  expect_true(all(setdiff(s[s != ""], utils::tail(s[s != ""], 1)) %in% r))
  expect_false(file.exists(file.path(tempfile(), "summary.md")))
  expect_error(write_report(blocks, folder, "Title", summary = "../s.md"), "Markdown file name")
  # A list of blocks marks each, keeping NULLs for write_report() to drop.
  m <- in_summary(list(report_text("a"), NULL))
  expect_true(m[[1]]$summary)
  expect_null(m[[2]])
})

# Guards: the embedded-image encoder matches RFC 4648 test vectors
test_that("base64 encoding matches the standard", {
  expect_equal(.base64(charToRaw("Man")), "TWFu")
  expect_equal(.base64(charToRaw("Ma")), "TWE=")
  expect_equal(.base64(charToRaw("M")), "TQ==")
  expect_equal(.base64(raw(0)), "")
  expect_equal(.base64(as.raw(0:255))[1], paste0(
    "AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8gISIjJCUmJygpKissLS4vMDEyMzQ1Njc4OTo7PD0+P0BB",
    "QkNERUZHSElKS0xNTk9QUVJTVFVWV1hZWltcXV5fYGFiY2RlZmdoaWprbG1ub3BxcnN0dXZ3eHl6e3x9fn+AgYKD",
    "hIWGh4iJiouMjY6PkJGSk5SVlpeYmZqbnJ2en6ChoqOkpaanqKmqq6ytrq+wsbKztLW2t7i5uru8vb6/wMHCw8TF",
    "xsfIycrLzM3Oz9DR0tPU1dbX2Nna29zd3t/g4eLj5OXm5+jp6uvs7e7v8PHy8/T19vf4+fr7/P3+/w=="
  ))
})

# Guards: a long table is cut, says so, and the whole of it is written beside the report
test_that("a long table is cut with a note and written in full as a CSV", {
  out <- file.path(tempfile("rep"))
  dir.create(out)
  big <- data.frame(id = 1:30, value = seq(0.123456, 3, length.out = 30))
  blocks <- list(report_heading("Big", 1L), report_heading("One", 2L), report_heading("Two", 2L),
                 report_table(big, "Rows", max_rows = 5L, csv = "rows", digits = 2L),
                 report_note("Read it so."))
  file <- write_report(blocks, out, "Big", svg = TRUE)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "The first 5 of 30 rows are shown; the whole table is in tables/rows.csv",
               fixed = TRUE)
  expect_match(html, "<p class=\"note\">Read it so.</p>", fixed = TRUE)
  expect_equal(nrow(utils::read.csv(file.path(out, "tables", "rows.csv"))), 30L)
  expect_match(html, "<td class=\"num\">0.12</td>", fixed = TRUE)
  expect_false(grepl("<td class=\"num\">6</td>", html, fixed = TRUE))
})

# Guards: heading anchors are unique, and no PDF engine is a warning, not an error
test_that("heading anchors are unique and a missing PDF engine only warns", {
  expect_equal(.slugs(c("Data", "Data", "A & B!", "")), c("data", "data-2", "a-b", "section"))
  skip_if(requireNamespace("pagedown", quietly = TRUE))
  f <- tempfile(fileext = ".html")
  writeLines("<html></html>", f)
  expect_warning(ok <- .report_pdf(f), "No PDF written")
  expect_false(ok)
})

test_that("whole numbers print as they are, not in scientific notation", {
  expect_equal(.cell_text(c(1228, 34990, NA)), c("1228", "34990", ""))
  expect_equal(.cell_text(c(0.12345, 2)), c("0.1235", "2"))
})

test_that("code keeps its lines, and names its language in the Markdown", {
  folder <- tempfile("report")
  file <- write_report(list(report_code(c("a: 1", "b: <2>"), "yaml")), folder, "Code")
  expect_match(paste(readLines(file), collapse = "\n"),
               "<pre><code>a: 1\nb: &lt;2&gt;</code></pre>", fixed = TRUE)
  expect_identical(readLines(file.path(folder, "report.md")), c("```yaml", "a: 1", "b: <2>", "```"))
  expect_error(report_table(data.frame(a = 1), csv = "../a"), "csv must be a file name")
})

test_that("a prompt shows apart, and a fourth level of heading is taken", {
  folder <- withr::local_tempdir()
  file <- write_report(list(report_heading("Deep", 4), report_prompt("Say", "<why>.")), folder, "P")
  html <- paste(readLines(file), collapse = "\n")
  expect_match(html, "<h4 id=\"deep\">Deep</h4>", fixed = TRUE)
  expect_match(html, "<p class=\"prompt\">To write: Say &lt;why&gt;.</p>", fixed = TRUE)
  expect_true("> To write: Say <why>." %in% readLines(file.path(folder, "report.md")))
  expect_error(report_heading("Too deep", 5), "1, 2, 3 or 4")
})
