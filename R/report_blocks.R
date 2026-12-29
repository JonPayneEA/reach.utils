#' Build a report from blocks
#'
#' A report is a list of blocks, written by [write_report()] as one self-contained HTML file,
#' with every figure embedded so it can be emailed or archived, and as Markdown beside it. The
#' blocks:
#'
#' - `report_heading()`: a section heading (level 1 for the title, 2 for a section, 3 and 4 below).
#' - `report_text()`: a paragraph; several strings are joined with spaces.
#' - `report_list()`: a bulleted list, one item a string.
#' - `report_code()`: a block of code, or text to be shown as typed.
#' - `report_table()`: a data frame, numbers to `digits` significant figures, with a caption.
#'   `max_rows` shows only the first rows and says how many there are; with `csv` the whole
#'   table is then also written to `tables/<csv>.csv` beside the report.
#' - `report_alert()`: a highlighted line, green when `ok` is `TRUE`, red otherwise.
#' - `report_figure()`: a plot, drawn by a function when the report is written.
#' - `report_image()`: a PNG already on disk, such as one a script has drawn.
#' - `report_note()`: a short line under a table or figure, saying how to read it.
#' - `report_prompt()`: what a person has still to write here. It shows apart from the rest, so none
#'   is missed.
#'
#' Text is written as plain text: it is escaped, so it cannot break the page.
#'
#' @param text Text: one string, or several for a paragraph.
#' @param level Heading level, 1 to 4.
#' @param items Character vector, one item each.
#' @param table A data frame.
#' @param language The code's language, for the Markdown copy, such as `"yaml"`.
#' @param caption Caption text.
#' @param max_rows The most rows to show, or `NULL` for all of them.
#' @param csv File name for the whole table when it is cut short, without `.csv`, or `NULL`.
#' @param digits Significant figures for numbers.
#' @param ok `TRUE` for a good outcome, `FALSE` for one to check.
#' @param name File name for the figure, without `.png`.
#' @param draw A function of no arguments that draws the figure.
#' @param width,height Figure size in inches.
#' @param file Path of an existing PNG file.
#' @param ... Strings joined with spaces into one paragraph, note or prompt.
#' @return A block: a list for [write_report()].
#' @examples
#' blocks <- list(
#'   report_heading("A short report", 1),
#'   report_text("Two numbers and", "a plot."),
#'   report_table(data.frame(x = 1:2, y = c(0.5, 0.25)), caption = "The numbers"),
#'   report_figure("line", function() plot(1:10), "A line", width = 5, height = 3)
#' )
#' write_report(blocks, tempfile("report"), "A short report")
#' @seealso [write_report()], [write_word()], [read_plot_notes()]
#' @name report_blocks
NULL

#' @rdname report_blocks
#' @export
report_heading <- function(text, level = 2L) {
  .report_check(is.character(text) && length(text) == 1, "text must be one string")
  .report_check(level %in% 1:4, "level must be 1, 2, 3 or 4")
  list(kind = "heading", text = text, level = as.integer(level))
}

#' @rdname report_blocks
#' @export
report_text <- function(...) {
  text <- unlist(list(...))
  .report_check(is.character(text) && length(text) > 0, "text must be strings")
  list(kind = "paragraph", text = paste(text, collapse = " "))
}

#' @rdname report_blocks
#' @export
report_list <- function(items) {
  .report_check(is.character(items) && length(items) > 0, "items must be strings")
  list(kind = "list", items = items)
}

#' @rdname report_blocks
#' @export
report_code <- function(text, language = "") {
  .report_check(is.character(text) && length(text) > 0, "text must be strings")
  list(kind = "code", text = paste(text, collapse = "\n"), language = language)
}

#' @rdname report_blocks
#' @export
report_table <- function(table, caption = NULL, max_rows = NULL, csv = NULL, digits = 4L) {
  .report_check(is.data.frame(table), "table must be a data frame")
  .report_check(is.null(csv) || .is_file_name(csv),
                "csv must be a file name of letters, digits, '_', '.' or '-'")
  list(kind = "table", table = as.data.frame(table), caption = caption, max_rows = max_rows,
       csv = csv, digits = digits)
}

#' @rdname report_blocks
#' @export
report_alert <- function(text, ok) {
  .report_check(is.character(text) && length(text) == 1, "text must be one string")
  list(kind = "alert", text = text, ok = isTRUE(ok))
}

#' @rdname report_blocks
#' @export
report_figure <- function(name, draw, caption, width = 9, height = 4.5) {
  .report_check(.is_file_name(name),
                "name must be a file name of letters, digits, '_', '.' or '-'")
  .report_check(is.function(draw), "draw must be a function that draws the figure")
  list(kind = "figure", name = name, draw = draw, caption = caption, width = width,
       height = height)
}

#' @rdname report_blocks
#' @export
report_image <- function(file, caption) {
  .report_check(is.character(file) && length(file) == 1 && file.exists(file),
                paste("No image", file))
  list(kind = "image", file = normalizePath(file), caption = caption)
}

#' @rdname report_blocks
#' @export
report_note <- function(...) {
  text <- unlist(list(...))
  .report_check(is.character(text) && length(text) > 0, "text must be strings")
  list(kind = "note", text = paste(text, collapse = " "))
}

#' @rdname report_blocks
#' @export
report_prompt <- function(...) {
  text <- unlist(list(...))
  .report_check(is.character(text) && length(text) > 0, "text must be strings")
  list(kind = "prompt", text = paste(text, collapse = " "))
}

# The blocks without the NULLs, once they are known to be blocks.
.checked_blocks <- function(blocks) {
  blocks <- Filter(Negate(is.null), blocks)
  .report_check(is.list(blocks) && length(blocks) > 0 &&
                  all(vapply(blocks, function(b) is.list(b) && !is.null(b$kind), logical(1))),
                "blocks must be a list of report blocks")
  blocks
}

# Stops with a plain message, no call, unless `ok` is TRUE.
.report_check <- function(ok, message) if (!isTRUE(ok)) stop(message, call. = FALSE)

.is_file_name <- function(x) {
  is.character(x) && length(x) == 1 && grepl("^[A-Za-z0-9_.-]+$", x)
}

#' Mark blocks for the summary
#'
#' A report has one source: its blocks. [write_report()] writes all of them as the report, and,
#' given `summary`, the blocks marked here as a short summary beside it, so the summary can
#' never say what the report does not. Mark the verdicts and what to do; leave the evidence
#' unmarked. Headings need no marking: a heading goes into the summary when a block marked
#' below it does. Figures stay in the report only.
#'
#' @param x A block, or a list of blocks (`NULL` entries are kept as `NULL`).
#' @return `x`, each block marked.
#' @examples
#' blocks <- list(
#'   report_heading("A short report", 1),
#'   in_summary(report_alert("The answer is 42.", TRUE)),
#'   report_heading("How it was worked out"),
#'   report_text("At length.")
#' )
#' folder <- tempfile("report")
#' write_report(blocks, folder, "A short report", summary = "summary.md")
#' cat(readLines(file.path(folder, "summary.md")), sep = "\n")
#' @seealso [write_report()], [report_blocks]
#' @export
in_summary <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.list(x) && !is.null(x$kind)) {
    x$summary <- TRUE
    return(x)
  }
  .report_check(is.list(x), "x must be a block or a list of blocks")
  lapply(x, in_summary)
}

# The summary's blocks: those marked, with the title and each heading that has a marked block
# below it before the next heading of its level or above; figures and images left out.
.summary_of <- function(blocks) {
  marked <- vapply(blocks, function(b) isTRUE(b$summary) && !b$kind %in% c("figure", "image"),
                   logical(1))
  heading <- vapply(blocks, function(b) b$kind == "heading", logical(1))
  level <- vapply(blocks, function(b) if (b$kind == "heading") b$level else NA_integer_,
                  integer(1))
  keep <- marked
  for (i in which(heading)) {
    if (level[i] == 1L) {
      keep[i] <- TRUE
      next
    }
    later <- seq_along(blocks) > i
    stop_at <- which(later & heading & level <= level[i])
    end <- if (length(stop_at)) stop_at[1] - 1L else length(blocks)
    below <- if (end > i) seq.int(i + 1L, end) else integer(0)
    keep[i] <- any(marked[below] & !heading[below])
  }
  blocks[keep]
}

#' Write a report
#'
#' Writes the blocks as `report.html`, one self-contained file with every figure embedded,
#' and `report.md` beside it, in `folder`. Figures from [report_figure()] are drawn into
#' `figures/` in the folder; images from [report_image()] are embedded from where they are.
#' Given `summary`, the blocks marked with [in_summary()] are also written there, as Markdown,
#' with a closing line pointing to the report.
#'
#' @param blocks A list of blocks from [report_heading()] and the like; `NULL` entries are
#'   dropped, so a block can be left out with `if`.
#' @param folder The folder to write into; made if missing.
#' @param title The page's title.
#' @param summary A file name for the summary in `folder`, such as `"summary.md"`, or `NULL`
#'   for none.
#' @param svg `TRUE` to write each drawn figure as SVG too, where R has the cairo device.
#' @param pdf `TRUE` to write `report.pdf` too. This needs the pagedown package and Chrome;
#'   without them it warns and carries on.
#' @return The path of `report.html`, invisibly.
#' @seealso [report_blocks], [in_summary()], and [write_word()] for a document to edit
#' @export
write_report <- function(blocks, folder, title, summary = NULL, svg = FALSE, pdf = FALSE) {
  blocks <- .checked_blocks(blocks)
  .report_check(is.character(title) && length(title) == 1, "title must be one string")
  .report_check(is.null(summary) || (is.character(summary) && length(summary) == 1 &&
                                       grepl("\\.md$", summary) && basename(summary) == summary),
                "summary must be a Markdown file name, such as summary.md, or NULL")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  html <- .render_report(blocks, folder, title, svg = svg, pdf = pdf)
  if (!is.null(summary)) {
    short <- c(.summary_of(blocks),
               list(report_text("The full report, with the evidence behind each line, every",
                                "table and every plot: report.html (or report.md).")))
    md <- paste(vapply(short, .md_block, character(1)), collapse = "\n\n")
    writeBin(charToRaw(enc2utf8(paste0(md, "\n"))), file.path(folder, summary))
  }
  invisible(html)
}

#' Read a script's HOW TO READ notes
#'
#' A script can carry a note beside each plot it draws: a line `# HOW TO READ <file>`, then
#' comment lines saying what the plot shows, what good looks like (`Good:`) and what should
#' worry you (`Worry if:`). `read_plot_notes()` reads them back, so a report can print the
#' same words under the plot, and the script and the report never disagree.
#'
#' @param script Path of the script.
#' @return A named list, one entry per plot file: `text` (the description, one string) and
#'   `points` (the `Good:`, `Worry if:` and like items, each one string).
#' @examples
#' script <- tempfile(fileext = ".R")
#' writeLines(c("# HOW TO READ flow.png",
#'              "# Flow through the event.",
#'              "# Good: a smooth recession.",
#'              "# Worry if: the line jumps."), script)
#' read_plot_notes(script)
#' @export
read_plot_notes <- function(script) {
  .report_check(is.character(script) && length(script) == 1 && file.exists(script),
                paste("No script", script))
  code <- readLines(script, warn = FALSE)
  starts <- grep("^\\s*# HOW TO READ ", code)
  notes <- lapply(starts, function(i) {
    j <- i + 1
    while (j <= length(code) && grepl("^\\s*#", code[j]) && !grepl("HOW TO READ", code[j])) {
      j <- j + 1
    }
    lines <- if (j > i + 1) sub("^\\s*# ?", "", code[seq.int(i + 1, j - 1)]) else character(0)
    # A line starting "Good:", "Worry if:" and the like starts a point; the indented lines
    # after it continue it. Lines before the first point are the description.
    text <- character(0)
    points <- character(0)
    for (line in lines) {
      if (grepl("^(Good|Worry if|What it shows|Typical):", line)) {
        points <- c(points, line)
      } else if (length(points)) {
        points[length(points)] <- paste(points[length(points)], trimws(line))
      } else {
        text <- c(text, trimws(line))
      }
    }
    list(text = paste(text, collapse = " "), points = points)
  })
  stats::setNames(notes, sub("^\\s*# HOW TO READ ", "", code[starts]))
}
