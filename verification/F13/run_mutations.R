# Run against the temporary package source copy from the repository root.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1L]]))
source_copy <- normalizePath(arguments[[1L]], winslash = "/")
file <- "R/Analysis_HelperFunction.R"
path <- file.path(source_copy, file)
stopifnot(!identical(normalizePath(path), normalizePath(file)))
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")

original_bytes <- readBin(path, "raw", n = file.info(path)$size)
original <- rawToChar(original_bytes)
run_mutation <- function(id, from, to, expected_case) {
  matches <- gregexpr(from, original, fixed = TRUE)[[1L]]
  stopifnot(length(matches) == 1L, matches[[1L]] > 0L)
  log <- file.path("verification/F13", paste0(id, ".log"))
  tryCatch({
    writeBin(charToRaw(sub(from, to, original, fixed = TRUE)), path)
    status <- system2(file.path(R.home("bin"), "Rscript.exe"),
                      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^Analysis_TableCutoff$")),
                      stdout = log, stderr = log)
    failures <- grep("^-- .*Failure", readLines(log, warn = FALSE), value = TRUE)
    stopifnot(status == 1L, any(grepl(expected_case, failures, fixed = TRUE)))
    cat(id, "detected by", expected_case, "\n")
  }, finally = writeBin(original_bytes, path))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size), original_bytes))
}

run_mutation("M-F13-001", "which(values > analysis_table_cutoff)",
             "which(values >= analysis_table_cutoff)", "TC-F13-003")
run_mutation("M-F13-002", "data$startOfPeriod[above]", "NULL", "TC-F13-002")
run_mutation("M-F13-003", "if (show_cutoff_details) cat(attr(myGraph, \"analysis_cutoff_details\"))",
             "invisible(NULL)", "TC-F13-004")
