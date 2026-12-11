# Run with Rscript --vanilla and pass SOP revisions 4 and 5 in that order.
paths <- commandArgs(trailingOnly = TRUE)
stopifnot(length(paths) == 2L, all(file.exists(paths)))

folders <- vapply(seq_along(paths), function(i) {
  folder <- tempfile("f15-sop-check-")
  dir.create(folder)
  unzip(paths[[i]], exdir = folder)
  folder
}, character(1L))
parts <- list.files(folders[[1L]], recursive = TRUE, all.files = TRUE)
stopifnot(identical(parts, list.files(folders[[2L]], recursive = TRUE, all.files = TRUE)))
old_hashes <- unname(tools::md5sum(file.path(folders[[1L]], parts)))
new_hashes <- unname(tools::md5sum(file.path(folders[[2L]], parts)))
changed <- parts[old_hashes != new_hashes]
stopifnot(setequal(changed, c("word/document.xml", "word/header1.xml")))

paragraphs <- function(folder, part) {
  xml2::xml_text(xml2::xml_find_all(xml2::read_xml(file.path(folder, part)), "//*[local-name()='p']"))
}
old_body <- paragraphs(folders[[1L]], "word/document.xml")
new_body <- paragraphs(folders[[2L]], "word/document.xml")
header <- paragraphs(folders[[2L]], "word/header1.xml")
section <- match("B. Purple Air data check", new_body)
note <- section + 1L
stopifnot(!is.na(section), identical(new_body[[3L]], "Revision 5 changes"),
          grepl("published range of 4 to 6 digits", new_body[[4L]], fixed = TRUE),
          grepl("API ID field on the MonitorStatus sheet", new_body[[note]], fixed = TRUE),
          grepl("4 to 6 digits", new_body[[note]], fixed = TRUE),
          identical(old_body[-c(3L, 4L)], new_body[-c(3L, 4L, note)]),
          identical(header[2:3], c("Revision No.: 5", "Date: 12/11/26")))

cat("Changed DOCX parts:", paste(changed, collapse = ", "), "\n")
cat(paste(header, collapse = " | "), "\n")
cat(new_body[[4L]], "\n", new_body[[note]], "\n", sep = "")
for (path in paths) {
  contents <- officer::docx_summary(officer::read_docx(path))
  cat(basename(path), "| document summary rows:", nrow(contents), "\n")
}
