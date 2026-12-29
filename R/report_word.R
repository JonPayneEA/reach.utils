# =============================================================================
# Tool: report_word
# Description: Writes report blocks as a Word document, through pandoc
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-29
# Tier: 1
# Inputs: report blocks (report_heading() and the like)
# Outputs: a .docx file
# Dependencies: pandoc; rmarkdown (suggested, to find RStudio's copy of it)
# =============================================================================

#' Write a report as a Word document
#'
#' Writes the blocks [write_report()] takes as a Word document to be edited: headings numbered and
#' in Word's own styles, a contents list, tables, figures and captions. [report_prompt()] marks
#' what is left for a person to write, on a yellow ground.
#'
#' It never overwrites. If `file` is there already the new document takes the next free name:
#' `draft.docx`, then `draft_2.docx`, then `draft_3.docx`. A document someone has edited is safe.
#'
#' Word fills in the contents list when it opens the document: answer Yes when it asks to update
#' the fields.
#'
#' It needs pandoc, which comes with RStudio and Quarto. [has_pandoc()] says whether R
#' can find one.
#'
#' @param blocks A list of blocks from [report_heading()] and the like; `NULL` entries are dropped.
#'   Level 2 headings become the document's main sections. A level 1 heading is left out, as `title`
#'   takes its place.
#' @param file The document's path, ending in `.docx`. Its folder is made if missing.
#' @param title The document's title.
#' @param template A Word document whose styles, page size, header and footer to use, such as a
#'   corporate template. `NULL` for this package's own.
#' @param contents `TRUE` for a contents list, down to the third level of heading.
#' @return The path of the document written, invisibly.
#' @examples
#' blocks <- list(
#'   report_heading("What was found"),
#'   report_text("Two numbers."),
#'   report_table(data.frame(x = 1:2, y = c(0.5, 0.25)), caption = "The numbers"),
#'   report_prompt("Say what they mean.")
#' )
#' if (has_pandoc()) write_word(blocks, file.path(tempdir(), "draft.docx"), "A draft")
#' @seealso [write_report()], [report_blocks]
#' @export
write_word <- function(blocks, file, title, template = NULL, contents = TRUE) {
  blocks <- .checked_blocks(blocks)
  .report_check(is.character(file) && length(file) == 1 && grepl("\\.docx$", file),
                "file must be one path ending in .docx")
  .report_check(is.character(title) && length(title) == 1, "title must be one string")
  .report_check(isTRUE(contents) || isFALSE(contents), "contents must be TRUE or FALSE")
  if (is.null(template)) {
    template <- system.file("word", "reference.docx", package = "reach.utils")
  }
  .report_check(is.character(template) && length(template) == 1 && file.exists(template),
                paste("There is no Word template at", template))
  pandoc <- .find_pandoc()
  .report_check(!is.null(pandoc),
                paste("A Word document needs pandoc, and R cannot find it. RStudio has one: run",
                      "this there, or install pandoc from https://pandoc.org"))

  work <- tempfile("word")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE))
  html <- c("<!DOCTYPE html>", "<html lang=\"en-GB\"><head><meta charset=\"utf-8\">",
            paste0("<title>", .html_escape(title), "</title></head><body>"),
            unlist(lapply(seq_along(blocks), function(i) .word_block(blocks[[i]], work, i))),
            "</body></html>")
  page <- file.path(work, "page.html")
  writeBin(charToRaw(enc2utf8(paste0(paste(html, collapse = "\n"), "\n"))), page)
  made <- file.path(work, "made.docx")
  args <- c(shQuote(page), "-f", "html", "-t", "docx", "-o", shQuote(made), "--number-sections",
            paste0("--reference-doc=", shQuote(normalizePath(template))),
            paste0("--resource-path=", shQuote(work)),
            if (contents) c("--toc", "--toc-depth=3", "-M", shQuote("toc-title=Contents")))
  said <- suppressWarnings(system2(pandoc, args, stdout = TRUE, stderr = TRUE))
  .report_check(file.exists(made),
                paste("pandoc could not write the document:", paste(said, collapse = " ")))

  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  file <- .free_name(file)
  .report_check(file.copy(made, file, overwrite = FALSE), paste("Could not write", file))
  invisible(file)
}

#' @rdname write_word
#' @export
has_pandoc <- function() !is.null(.find_pandoc())

# The path of pandoc: the one on the PATH, or the copy RStudio brings, or NULL.
.find_pandoc <- function() {
  on_path <- Sys.which("pandoc")
  if (nzchar(on_path)) return(unname(on_path))
  if (!requireNamespace("rmarkdown", quietly = TRUE)) return(NULL)
  found <- rmarkdown::find_pandoc()$dir
  if (is.null(found) || !nzchar(found)) return(NULL)
  file.path(found, if (.Platform$OS.type == "windows") "pandoc.exe" else "pandoc")
}

# `file`, or the first of file_2, file_3 and so on that is not there yet.
.free_name <- function(file) {
  out <- file
  n <- 1L
  while (file.exists(out)) {
    n <- n + 1L
    out <- sub("\\.docx$", paste0("_", n, ".docx"), file)
  }
  out
}

# A block as the plain HTML pandoc turns into Word. `custom-style` names a style in the template.
.word_block <- function(block, work, i) {
  styled <- function(style, text) {
    paste0("<div custom-style=\"", style, "\"><p>", .html_escape(text), "</p></div>")
  }
  switch(block$kind,
    # The title stands for level 1, so each heading moves up one.
    heading = if (block$level > 1L) {
      sprintf("<h%d>%s</h%d>", block$level - 1L, .html_escape(block$text), block$level - 1L)
    },
    paragraph = paste0("<p>", .html_escape(block$text), "</p>"),
    note = styled("Note", block$text),
    prompt = styled("To Write", paste("To write:", block$text)),
    alert = styled(if (block$ok) "Passed" else "Flagged", block$text),
    list = paste0("<ul>", paste0("<li>", .html_escape(block$items), "</li>", collapse = ""),
                  "</ul>"),
    code = paste0("<pre><code>", .html_escape(block$text), "</code></pre>"),
    table = .word_table(block),
    figure = {
      name <- sprintf("figure_%d.png", i)
      .draw_png(file.path(work, name), block$draw, block$width, block$height)
      .word_figure(name, block$caption)
    },
    image = {
      name <- sprintf("figure_%d.%s", i, tolower(tools::file_ext(block$file)))
      file.copy(block$file, file.path(work, name))
      .word_figure(name, block$caption)
    }
  )
}

.word_figure <- function(name, caption) {
  paste0("<figure><img src=\"", name, "\" alt=\"", .html_escape(caption), "\"><figcaption>",
         .html_escape(caption), "</figcaption></figure>")
}

.word_table <- function(block) {
  caption <- if (!is.null(block$caption)) .html_escape(block$caption)
  shown <- .table_shown(block)
  df <- shown$table
  if (!nrow(df)) return(paste0("<p>", caption, if (!is.null(caption)) ": ", "<em>none.</em></p>"))
  cells <- lapply(df, .cell_text, digits = block$digits)
  align <- ifelse(vapply(df, is.numeric, logical(1)), " style=\"text-align:right\"", "")
  row <- function(tag, text) {
    paste0("<tr>", paste0("<", tag, align, ">", .html_escape(text), "</", tag, ">", collapse = ""),
           "</tr>")
  }
  rows <- vapply(seq_len(nrow(df)), function(i) {
    row("td", vapply(cells, `[`, character(1), i))
  }, character(1))
  widths <- .word_widths(cells, names(df))
  paste0(
    "<table>", if (!is.null(caption)) paste0("<caption>", caption, "</caption>"),
    "<colgroup>", paste0(sprintf("<col style=\"width: %.1f%%\">", 100 * widths), collapse = ""),
    "</colgroup><thead>", row("th", names(df)), "</thead><tbody>", paste(rows, collapse = "\n"),
    "</tbody></table>",
    if (!is.null(shown$more)) {
      paste0("<div custom-style=\"Note\"><p>", .html_escape(shown$more), "</p></div>")
    }
  )
}

# Each column's share of the page's width, which holds about 95 characters of table text. A column
# asks for its longest cell, up to 45 characters. When that is too much for the page the columns
# that can wrap give way, down to their longest word. A table with an empty column is there to be
# filled in, so it takes the whole page.
.word_widths <- function(cells, names, line = 95) {
  room <- 3
  each <- vapply(seq_along(cells), function(j) {
    text <- c(names[j], cells[[j]])
    blank <- !any(nzchar(cells[[j]]))
    word <- max(nchar(unlist(strsplit(text, "[[:space:]]+"))), 1L)
    c(least = word, most = max(min(max(nchar(text), if (blank) 25L), 45L), word), blank = blank)
  }, numeric(3)) + c(room, room, 0)
  least <- each["least", ]
  width <- each["most", ]
  if (sum(width) > line) {
    give <- width - least
    width <- least + give * max(0, line - sum(least)) / max(sum(give), 1)
  }
  width / (if (any(each["blank", ] > 0)) sum(width) else max(sum(width), line))
}
