# Run from the repository root against a temporary package source copy.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1L]]))
source_copy <- normalizePath(arguments[[1L]], winslash = "/")
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")

run_mutation <- function(id, platform, original_piece, changed_piece, expected_case) {
  template <- file.path("data-raw", paste0("Report_", platform, "Template.Rmd"))
  path <- file.path(source_copy, template)
  stopifnot(!identical(normalizePath(path), normalizePath(template)))
  original <- readBin(path, "raw", n = file.info(path)$size)
  original_text <- rawToChar(original)
  anchors <- gregexpr(original_piece, original_text, fixed = TRUE)[[1L]]
  stopifnot(length(anchors) == 1L, anchors[[1L]] > 0L)

  log <- file.path("verification/F10", paste0(id, ".log"))
  tryCatch({
    changed <- sub(original_piece, changed_piece, original_text, fixed = TRUE)
    writeBin(charToRaw(changed), path)
    status <- system2(
      file.path(R.home("bin"), "Rscript.exe"),
      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^Report_CompletenessColors$")),
      stdout = log, stderr = log
    )
    cat("\nRscript exit code: ", status, "\n", file = log, append = TRUE, sep = "")
    failures <- grep(
      "Failure (", readLines(log, warn = FALSE), fixed = TRUE, value = TRUE
    )
    actual_cases <- unique(sub("^.*(TC-F10-[0-9]{3}).*$", "\\1", failures))
    stopifnot(status == 1L, identical(actual_cases, expected_case))
    cat(id, "detected by", expected_case, "\n")
  }, finally = writeBin(original, path))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size), original))
}

run_mutation("M-F10-001", "Clarity", "percentage <= 25", "percentage < 25", "TC-F10-001")
run_mutation("M-F10-002", "PurpleAir", "percentage <= 25", "percentage < 25", "TC-F10-002")
run_mutation("M-F10-003", "Clarity", "[[:blank:]]*%$", "[[:blank:]]*%.*$", "TC-F10-003")
run_mutation("M-F10-004", "PurpleAir", "[[:blank:]]*%$", "[[:blank:]]*%.*$", "TC-F10-004")
