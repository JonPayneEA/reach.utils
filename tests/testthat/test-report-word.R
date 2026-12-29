# A document's paragraphs as "style: text", read from the .docx itself.
paragraphs <- function(file) {
  xml <- word_part(file, "word/document.xml")
  p <- regmatches(xml, gregexpr("(?s)<w:p>.*?</w:p>", xml, perl = TRUE))[[1]]
  style <- ifelse(grepl("w:pStyle", p), sub("(?s).*?<w:pStyle w:val=\"([^\"]*)\".*", "\\1", p,
                                            perl = TRUE), "")
  text <- vapply(regmatches(p, gregexpr("<w:t[ >][^<]*", p)), function(t) {
    paste(sub("^<w:t[^>]*>", "", t), collapse = "")
  }, "")
  paste0(style, ": ", text)
}

word_part <- function(file, part) {
  folder <- withr::local_tempdir()
  utils::unzip(file, files = part, exdir = folder)
  paste(readLines(file.path(folder, part), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

blocks <- list(
  report_heading("The title", 1),
  report_heading("First"),
  report_text("A *plain* <b>line</b> & more_1."),
  NULL,
  report_heading("Below", 3),
  report_prompt("Say what", "it means."),
  report_note("How to read it."),
  report_alert("Look at this.", FALSE),
  report_alert("This is well.", TRUE),
  report_list(c("one", "two")),
  report_table(data.frame(name = c("a", "b"), value = c(0.5, NA)), "The numbers"),
  report_figure("line", function() plot(1:3), "A line", width = 4, height = 3)
)

test_that("write_word() writes each block in its own style, as plain text", {
  skip_if_not(has_pandoc(), "pandoc is not installed")
  file <- write_word(blocks, file.path(withr::local_tempdir(), "new", "draft.docx"), "The title")
  got <- paragraphs(file)
  # Level 2 is the document's first level; the title is not repeated as a heading.
  expect_identical(grep("^Title: ", got, value = TRUE), "Title: The title")
  expect_identical(grep("^Heading", got, value = TRUE), c("Heading1: 1First", "Heading2: 1.1Below"))
  for (line in c("A *plain* &lt;b&gt;line&lt;/b&gt; &amp; more_1.",
                 "ToWrite: To write: Say what it means.", "Note: How to read it.",
                 "Flagged: Look at this.", "Passed: This is well.",
                 "Caption: The numbers", "Caption: A line")) {
    expect_true(any(grepl(line, got, fixed = TRUE)), info = line)
  }
  xml <- word_part(file, "word/document.xml")
  expect_identical(lengths(regmatches(xml, gregexpr("<w:tr>", xml))), 3L)
  expect_match(xml, "<w:drawing>", fixed = TRUE)
  expect_match(xml, "Contents", fixed = TRUE)
  # The styles are this package's: A4 paper. Versions of pandoc differ in the attributes' order.
  paper <- regmatches(xml, regexpr("<w:pgSz[^>]*>", xml))
  expect_match(paper, "w:w=\"11906\"", fixed = TRUE)
  expect_match(paper, "w:h=\"16838\"", fixed = TRUE)
})

test_that("write_word() never overwrites a document", {
  skip_if_not(has_pandoc(), "pandoc is not installed")
  file <- file.path(withr::local_tempdir(), "draft.docx")
  writeLines("edited by hand", file)
  one <- list(report_text("New."))
  expect_identical(basename(write_word(one, file, "T")), "draft_2.docx")
  expect_identical(basename(write_word(one, file, "T")), "draft_3.docx")
  expect_identical(readLines(file), "edited by hand")
})

test_that("write_word() says what is wrong, and says so when there is no pandoc", {
  one <- list(report_text("New."))
  expect_error(write_word(list(), "a.docx", "T"), "list of report blocks")
  expect_error(write_word(one, "a.doc", "T"), "ending in .docx")
  expect_error(write_word(one, "a.docx", "T", template = "gone.docx"), "no Word template at gone")
  testthat::local_mocked_bindings(.find_pandoc = function() NULL)
  expect_false(has_pandoc())
  expect_error(write_word(one, "a.docx", "T"), "needs pandoc")
})

test_that("a column is as wide as its text needs, and a small table does not fill the page", {
  widths <- function(...) .word_widths(list(...), rep("a", ...length()))
  # Cells of 7 and 16 characters, each with 3 to spare: 10 and 19 of the 95 across.
  expect_equal(widths("1234567", "sixteen letters."), c(10, 19) / 95)
  # Two columns of 45 at most ask for 48 each. A date asks for 13 and cannot wrap, so the two share
  # the other 82.
  long <- strrep("ab ", 60)
  expect_equal(widths(long, "2026-01-01", long), c(41, 13, 41) / 95)
  # An empty column makes room to write: 25 and 3 beside 1 and 3, over the whole page.
  expect_equal(widths("x", c("", "")), c(4, 28) / 32)
})
