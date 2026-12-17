# Run with Rscript --vanilla BUG-INR-016.R <source-directory-or-installed> <output.pdf>.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)

template <- if (args[[1L]] == "installed") {
  system.file("report-templates", "Report_ClarityTemplate.Rmd", package = "CoAirSensor", mustWork = TRUE)
} else {
  file.path(args[[1L]], "inst", "report-templates", "Report_ClarityTemplate.Rmd")
}
lines <- readLines(template, warn = FALSE)
status_start <- which(startsWith(lines, "# 1. Current sensors"))
completeness_start <- which(startsWith(lines, "## 3.1 Archived data assessment"))
appendix_start <- which(startsWith(lines, "# Appendix A"))
section <- lines[c(seq_len(status_start - 1L), completeness_start:(appendix_start - 1L))]

data <- tibble::tibble(
  sensor_index = c("DRQPE4506", "DPBUF7716", "DJKLH2034", "DWIDE1000"),
  ShortCode = c("MNM", "JWP", "THC", "WMWM"),
  Time = c("Full", "Full", "Miss: 0.42 %", "Null"),
  `PM25 Raw` = c("Full", "Miss: 0.83 %", "Miss: 21.67 %", "Null"),
  `PM25 Value` = `PM25 Raw`, `NO2 Raw` = `PM25 Raw`, `NO2 Value` = `PM25 Raw`,
  `Temp Raw` = `PM25 Raw`, `Temp Value` = `PM25 Raw`,
  `Humid. Raw` = `PM25 Raw`, `Humid. Value` = `PM25 Raw`
)
scratch <- tempfile("clarity-completeness-")
dir.create(scratch)
input <- file.path(scratch, "completeness.Rmd")
writeLines(section, input, useBytes = TRUE)
render_env <- new.env()
render_env$`%>%` <- magrittr::`%>%`
pdf <- rmarkdown::render(input, envir = render_env, output_file = as.character(fs::path_abs(args[[2L]])),
                        params = list(title = "Clarity completeness layout replay",
                                      myData = list(CompleteCheck = data)), quiet = TRUE)

words <- pdftools::pdf_data(pdf)[[1L]]
code_header <- subset(words, text == "Code")
time_header <- subset(words, text == "Time")
header_gap <- if (nrow(code_header) == 1L && nrow(time_header) == 1L) {
  time_header$x - (code_header$x + code_header$width)
} else {
  NA_integer_
}
cat("Code to Time header gap (points):", header_gap, "\n")

bitmap <- pdftools::pdf_render_page(pdf, dpi = 72, numeric = TRUE)
colors <- grDevices::col2rgb(c("#80EF80", "#80EF80", "#FFEE8C", "#FAA0A0")) / 255
gaps <- vapply(seq_len(nrow(data)), function(i) {
  id <- subset(words, text == data$sensor_index[i])
  code <- subset(words, text == data$ShortCode[i])
  stopifnot(nrow(id) == 1L, nrow(code) == 1L, abs(id$y - code$y) <= 1L)

  # Scan the colored cell above its text, using 72 dpi so pixels map to points.
  scanline <- bitmap[code$y - 1L, , 1:3]
  matching <- rowSums(abs(sweep(scanline, 2L, colors[, i])) < 2 / 255) == 3L
  stopifnot(any(matching))
  edge <- which(matching)[1L] - 1L
  edge - (code$x + code$width)
}, numeric(1L))
names(gaps) <- data$ShortCode
cat("Site code to colored Time cell gaps (points):\n")
print(gaps)
stopifnot(is.finite(header_gap), header_gap > 0, all(gaps > 0))
