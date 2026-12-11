# Run from the repository root against a temporary package source copy.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1L]]))
source_copy <- normalizePath(arguments[[1L]], winslash = "/")
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")

run_mutation <- function(id, file, original_piece, changed_piece, expected_cases) {
  path <- file.path(source_copy, file)
  stopifnot(!identical(normalizePath(path), normalizePath(file)))
  original <- readBin(path, "raw", n = file.info(path)$size)
  original_text <- rawToChar(original)
  anchors <- gregexpr(original_piece, original_text, fixed = TRUE)[[1L]]
  stopifnot(length(anchors) == 1L, anchors[[1L]] > 0L)
  log <- file.path("verification/F12", paste0(id, ".log"))
  tryCatch({
    changed <- sub(original_piece, changed_piece, original_text, fixed = TRUE)
    writeBin(charToRaw(changed), path)
    status <- system2(
      file.path(R.home("bin"), "Rscript.exe"),
      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^Analysis_AveragingLabels$")),
      stdout = log, stderr = log
    )
    cat("\nRscript exit code: ", status, "\n", file = log, append = TRUE, sep = "")
    failures <- grep("Failure (", readLines(log, warn = FALSE), fixed = TRUE, value = TRUE)
    actual_cases <- unique(sub("^.*(TC-F12-[0-9]{3}).*$", "\\1", failures))
    stopifnot(status == 1L, setequal(actual_cases, expected_cases))
    cat(id, "detected by", paste(actual_cases, collapse = ", "), "\n")
  }, finally = writeBin(original, path))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size), original))
}

helper <- "R/Analysis_HelperFunction.R"
template <- "data-raw/Analysis_TemplateNO2.Rmd"
plot_cases <- c("TC-F12-001", "TC-F12-002", "TC-F12-003", "TC-F12-004")
note_line <- grep("referenceNote = ", readLines(file.path(source_copy, helper)), fixed = TRUE, value = TRUE)
stopifnot(length(note_line) == 1L)

run_mutation("M-F12-001", helper, "EPA 24-hour reference (35", "Hourly standard (35", plot_cases)
run_mutation("M-F12-002", helper, trimws(note_line), "referenceNote = NULL", plot_cases)
run_mutation("M-F12-003", helper, "hourlyValue = 35.0,", "hourlyValue = 36.0,", plot_cases)
run_mutation("M-F12-004", template, "NO2 Raw, Hourly", "NO2 Raw, Daily", "TC-F12-005")
run_mutation("M-F12-005", template, "NO2 Calibrated, Hourly", "NO2 Calibrated, Daily", "TC-F12-005")
