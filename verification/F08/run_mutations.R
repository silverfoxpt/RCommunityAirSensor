# Run from the repository root against a temporary package source copy.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1]]))
source_copy <- normalizePath(arguments[[1]], winslash = "/")
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")

run_mutation <- function(id, file, original_line, changed_line, expected_cases) {
  path <- file.path(source_copy, file)
  stopifnot(!identical(normalizePath(path, winslash = "/"), normalizePath(file, winslash = "/")))
  original <- readBin(path, "raw", n = file.info(path)$size)
  original_text <- rawToChar(original)
  match_positions <- gregexpr(original_line, original_text, fixed = TRUE)[[1]]
  stopifnot(length(match_positions) == 1L, match_positions[1] > 0L)
  log <- file.path("verification/F08", paste0(id, ".log"))
  tryCatch({
    changed <- sub(original_line, changed_line, original_text, fixed = TRUE)
    writeBin(charToRaw(changed), path)
    status <- system2(
      file.path(R.home("bin"), "Rscript.exe"),
      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^Qualtrics_DistributionHost$")),
      stdout = log, stderr = log
    )
    cat("\nRscript exit code: ", status, "\n", file = log, append = TRUE, sep = "")
    failures <- grep(
      "(Failure|Error) \\('test-Qualtrics_DistributionHost[.]R:",
      readLines(log, warn = FALSE), value = TRUE
    )
    actual_cases <- unique(sub("^.*(TC-F08-[0-9]{3}).*$", "\\1", failures))
    stopifnot(status == 1L, setequal(actual_cases, expected_cases))
    cat(id, "detected by", paste(actual_cases, collapse = ", "), "\n")
  }, finally = writeBin(original, path))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size), original))
}

run_mutation("M-F08-001", "R/Qualtrics_Helper_Main.R",
             "{base_url}/API/v3/distributions", "https://usf.az1.qualtrics.com/API/v3/distributions",
             c("TC-F08-001", "TC-F08-003", "TC-F08-004", "TC-F08-005"))
run_mutation("M-F08-002", "R/Qualtrics_Helper_Secondary.R",
             "mailingListName, base_url = base_url)", "mailingListName)",
             c("TC-F08-002", "TC-F08-003", "TC-F08-004", "TC-F08-005"))
run_mutation("M-F08-003", "R/Qualtrics_Helper_Secondary.R",
             "                          base_url = base_url)", "                          base_url = \"https://usf.az1.qualtrics.com\")",
             c("TC-F08-002", "TC-F08-003", "TC-F08-004", "TC-F08-005"))
run_mutation("M-F08-004", "R/Qualtrics_Weekly_SendReminder.R",
             'logfile$OriginDate == start_of_current_week & logfile$Action == "RetrieveResponse", ,',
             'logfile$OriginDate == start_of_current_week & logfile$Action == "RetrieveResponse",',
             "TC-F08-005")
