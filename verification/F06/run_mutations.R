# Run from the repository root against the temporary package source copy.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1]]))
source_copy <- normalizePath(arguments[[1]], winslash = "/")
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")
helper <- file.path(source_copy, "R", "Report_HelperClarity.R")
workspace_helper <- normalizePath("R/Report_HelperClarity.R", winslash = "/")
stopifnot(!identical(normalizePath(helper, winslash = "/"), workspace_helper))
original <- readBin(helper, "raw", n = file.info(helper)$size)
original_text <- rawToChar(original)

run_mutation <- function(id, original_line, changed_line, expected_cases) {
  match_positions <- gregexpr(original_line, original_text, fixed = TRUE)[[1]]
  stopifnot(length(match_positions) == 1L, match_positions[1] > 0L)
  log <- file.path("verification/F06", paste0(id, ".log"))
  tryCatch({
    changed <- sub(original_line, changed_line, original_text, fixed = TRUE)
    writeBin(charToRaw(changed), helper)
    status <- system2(
      file.path(R.home("bin"), "Rscript.exe"),
      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^Clarity_Humidity$")),
      stdout = log, stderr = log
    )
    cat("\nRscript exit code:", status, "\n", file = log, append = TRUE)
    output <- readLines(log, warn = FALSE)
    failures <- grep("Failure (", output, fixed = TRUE, value = TRUE)
    actual_cases <- sub("^.*(TC-F06-[0-9]{3}).*$", "\\1", failures)
    stopifnot(status == 1L, setequal(actual_cases, expected_cases))
    cat(id, "detected by", paste(actual_cases, collapse = ", "), "\n")
  }, finally = writeBin(original, helper))
  stopifnot(identical(readBin(helper, "raw", n = file.info(helper)$size), original))
}

run_mutation("M-F06-001", "dplyr::filter(value > spike_threshold)",
             "dplyr::filter(value >= spike_threshold)",
             c("TC-F06-001", "TC-F06-002", "TC-F06-003"))
run_mutation("M-F06-002", "humidity ~ humidity_threshold,",
             "humidity ~ 101,", "TC-F06-002")
