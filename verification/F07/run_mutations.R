# Run from the repository root against a temporary package source copy.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1]]))
source_copy <- normalizePath(arguments[[1]], winslash = "/")
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")
helper <- file.path(source_copy, "R", "Download_HelperClarity.R")
workspace_helper <- normalizePath("R/Download_HelperClarity.R", winslash = "/")
stopifnot(!identical(normalizePath(helper, winslash = "/"), workspace_helper))
original <- readBin(helper, "raw", n = file.info(helper)$size)
original_text <- rawToChar(original)

run_mutation <- function(id, original_line, changed_line, expected_cases) {
  match_positions <- gregexpr(original_line, original_text, fixed = TRUE)[[1]]
  stopifnot(length(match_positions) == 1L, match_positions[1] > 0L)
  log <- file.path("verification/F07", paste0(id, ".log"))
  tryCatch({
    changed <- sub(original_line, changed_line, original_text, fixed = TRUE)
    writeBin(charToRaw(changed), helper)
    status <- system2(
      file.path(R.home("bin"), "Rscript.exe"),
      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^Clarity_HistoricalReport$")),
      stdout = log, stderr = log
    )
    cat("\nRscript exit code: ", status, "\n", file = log, append = TRUE, sep = "")
    failures <- grep(
      "(Failure|Error) \\('test-Clarity_HistoricalReport[.]R:",
      readLines(log, warn = FALSE), value = TRUE
    )
    actual_cases <- unique(sub("^.*(TC-F07-[0-9]{3}).*$", "\\1", failures))
    stopifnot(status == 1L, setequal(actual_cases, expected_cases))
    cat(id, "detected by", paste(actual_cases, collapse = ", "), "\n")
  }, finally = writeBin(original, helper))
  stopifnot(identical(readBin(helper, "raw", n = file.info(helper)$size), original))
}

run_mutation("M-F07-001", "if (length(urls) > 1L)", "if (length(urls) > 2L)", "TC-F07-002")
run_mutation(
  "M-F07-002",
  'stop("Clarity report ", reportId, " timed out after ", max_attempts, " status checks.", call. = FALSE)',
  "return(NULL)", "TC-F07-004"
)
run_mutation(
  "M-F07-003",
  'stop("Clarity report ", reportId, " failed. ", detail, call. = FALSE)',
  'stop("Clarity report ", reportId, " failed.", call. = FALSE)',
  c("TC-F07-003", "TC-F07-007")
)
