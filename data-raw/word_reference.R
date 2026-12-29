# Makes inst/word/reference.docx, the styles write_word() uses: A4, Arial, the colours of the HTML
# report, ruled tables, a shaded style for what is left to write, and page numbers. It starts from
# pandoc's own reference document. Run it from the package's folder after changing a style:
#   Rscript data-raw/word_reference.R

work <- tempfile("reference")
dir.create(work)
base <- file.path(work, "pandoc.docx")
stopifnot(system2("pandoc", c("-o", base, "--print-default-data-file", "reference.docx")) == 0)
parts <- file.path(work, "parts")
utils::unzip(base, exdir = parts)

read_part <- function(name) paste(readLines(file.path(parts, name), warn = FALSE), collapse = "\n")
write_part <- function(text, name) writeLines(text, file.path(parts, name), useBytes = TRUE)

styles <- read_part("word/styles.xml")

# One style, replacing pandoc's of the same id if it has one.
set_style <- function(id, name, ppr = "", rpr = "", based = "Normal", type = "paragraph",
                      next_id = "BodyText", more = "") {
  old <- paste0("(?s)<w:style [^>]*w:styleId=\"", id, "\".*?</w:style>")
  styles <<- sub(old, "", styles, perl = TRUE)
  new <- paste0(
    "<w:style w:type=\"", type, "\" w:styleId=\"", id, "\"",
    if (type == "table") " w:default=\"1\"", "><w:name w:val=\"", name, "\"/>",
    "<w:basedOn w:val=\"", based, "\"/>",
    if (type == "paragraph") paste0("<w:next w:val=\"", next_id, "\"/>"),
    "<w:qFormat/>",
    if (nzchar(ppr)) paste0("<w:pPr>", ppr, "</w:pPr>"),
    if (nzchar(rpr)) paste0("<w:rPr>", rpr, "</w:rPr>"), more, "</w:style>")
  styles <<- sub("</w:styles>", paste0(new, "\n</w:styles>"), styles, fixed = TRUE)
}
size <- function(half_points) {
  sprintf("<w:sz w:val=\"%d\"/><w:szCs w:val=\"%d\"/>", half_points, half_points)
}
space <- function(before, after) {
  sprintf("<w:spacing w:before=\"%d\" w:after=\"%d\"/>", before, after)
}

styles <- sub("(?s)<w:rPrDefault>.*?</w:rPrDefault>", paste0(
  "<w:rPrDefault><w:rPr><w:rFonts w:ascii=\"Arial\" w:hAnsi=\"Arial\" w:cs=\"Arial\" ",
  "w:eastAsia=\"Arial\"/>", size(21),
  "<w:lang w:val=\"en-GB\"/></w:rPr></w:rPrDefault>"),
  styles, perl = TRUE)

teal <- "<w:color w:val=\"236B83\"/>"
grey <- "<w:color w:val=\"5B6770\"/>"
keep <- "<w:keepNext/><w:keepLines/>"
set_style("BodyText", "Body Text", ppr = space(0, 140))
set_style("Compact", "Compact", ppr = space(30, 30), based = "BodyText")
set_style("Title", "Title", ppr = space(0, 240), rpr = paste0("<w:b/>", teal, size(44)))
heads <- list(c(34, 420, 140), c(27, 300, 110), c(23, 240, 90), c(21, 200, 70))
for (i in seq_along(heads)) {
  h <- heads[[i]]
  set_style(paste0("Heading", i), paste("heading", i),
            ppr = paste0(keep, space(h[2], h[3]), "<w:outlineLvl w:val=\"", i - 1, "\"/>"),
            rpr = paste0("<w:b/>", teal, size(h[1])))
}
set_style("TOCHeading", "TOC Heading", ppr = paste0(keep, space(240, 120)),
          rpr = paste0("<w:b/>", teal, size(27)))
for (i in 1:3) {
  set_style(paste0("TOC", i), paste("toc", i), next_id = "Normal",
            ppr = paste0("<w:tabs><w:tab w:val=\"right\" w:leader=\"dot\" w:pos=\"9638\"/></w:tabs>",
                         space(0, 60), sprintf("<w:ind w:left=\"%d\"/>", 220L * (i - 1L))))
}
set_style("Caption", "Caption", ppr = space(60, 180), rpr = paste0(grey, size(18)))
set_style("TableCaption", "Table Caption", ppr = paste0("<w:keepNext/>", space(240, 60)),
          based = "Caption")
set_style("ImageCaption", "Image Caption", based = "Caption")
set_style("Figure", "Figure", ppr = space(200, 0))
set_style("CaptionedFigure", "Captioned Figure", ppr = paste0("<w:keepNext/>", space(200, 0)),
          based = "Figure")
set_style("Note", "Note", ppr = space(100, 180), rpr = paste0(grey, size(18)), based = "BodyText")
box <- function(edge, fill) {
  paste0(
    "<w:pBdr><w:left w:val=\"single\" w:sz=\"24\" w:space=\"8\" w:color=\"", edge, "\"/></w:pBdr>",
    "<w:shd w:val=\"clear\" w:color=\"auto\" w:fill=\"", fill, "\"/>", space(140, 140),
    "<w:ind w:left=\"200\"/>")
}
set_style("ToWrite", "To Write", ppr = box("E0A100", "FFF6DC"), based = "BodyText")
set_style("Flagged", "Flagged", ppr = box("A12A2A", "F8E6E6"), based = "BodyText")
set_style("Passed", "Passed", ppr = box("2F6B2F", "E9F3E6"), based = "BodyText")
rule <- function(side) {
  sprintf("<w:%s w:val=\"single\" w:sz=\"4\" w:space=\"0\" w:color=\"C3CBD1\"/>", side)
}
set_style("Table", "Table", type = "table", based = "TableNormal", rpr = size(17), more = paste0(
  "<w:tblPr><w:tblBorders>", paste(vapply(c("top", "bottom", "insideH"), rule, ""), collapse = ""),
  "</w:tblBorders><w:tblCellMar><w:left w:w=\"80\" w:type=\"dxa\"/>",
  "<w:right w:w=\"80\" w:type=\"dxa\"/></w:tblCellMar></w:tblPr>",
  "<w:tblStylePr w:type=\"firstRow\"><w:rPr><w:b/></w:rPr><w:tcPr>",
  "<w:shd w:val=\"clear\" w:color=\"auto\" w:fill=\"E6EEF1\"/></w:tcPr></w:tblStylePr>"))
write_part(styles, "word/styles.xml")

# A4 with 2 cm margins, and the page number at the foot.
ns <- paste0("xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
             "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\"")
write_part(paste0(
  "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n<w:ftr ", ns, "><w:p><w:pPr>",
  "<w:jc w:val=\"right\"/></w:pPr><w:r><w:rPr>", grey, size(17), "</w:rPr>",
  "<w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:rPr>", grey, size(17), "</w:rPr>",
  "<w:instrText xml:space=\"preserve\"> PAGE </w:instrText></w:r><w:r><w:rPr>", grey, size(17),
  "</w:rPr><w:fldChar w:fldCharType=\"end\"/></w:r></w:p></w:ftr>"), "word/footer1.xml")
document <- read_part("word/document.xml")
document <- sub("(?s)<w:sectPr>.*?</w:sectPr>", paste0(
  "<w:sectPr><w:footerReference w:type=\"default\" r:id=\"rId90\"/>",
  "<w:footnotePr><w:numRestart w:val=\"eachSect\"/></w:footnotePr>",
  "<w:pgSz w:w=\"11906\" w:h=\"16838\"/>",
  "<w:pgMar w:top=\"1134\" w:right=\"1134\" w:bottom=\"1134\" w:left=\"1134\" ",
  "w:header=\"567\" w:footer=\"567\" w:gutter=\"0\"/></w:sectPr>"), document, perl = TRUE)
write_part(document, "word/document.xml")
rels <- "word/_rels/document.xml.rels"
write_part(sub("</Relationships>", paste0(
  "<Relationship Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/",
  "footer\" Id=\"rId90\" Target=\"footer1.xml\"/></Relationships>"), read_part(rels),
  fixed = TRUE), rels)
write_part(sub("</Types>", paste0(
  "<Override PartName=\"/word/footer1.xml\" ContentType=\"application/vnd.openxmlformats-",
  "officedocument.wordprocessingml.footer+xml\"/></Types>"), read_part("[Content_Types].xml"),
  fixed = TRUE), "[Content_Types].xml")

out <- file.path(getwd(), "inst", "word", "reference.docx")
unlink(out)
old <- setwd(parts)
utils::zip(out, list.files(".", recursive = TRUE, all.files = TRUE), flags = "-q9XD")
setwd(old)
message("Written: ", out)
