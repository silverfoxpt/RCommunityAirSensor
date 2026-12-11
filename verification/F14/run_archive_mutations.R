# Run from the repository root with an isolated package source directory.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[[1L]]))
source_copy <- normalizePath(args[[1L]], winslash = "/")
file <- "R/Report_HelperCompleteness.R"
path <- file.path(source_copy, file)
stopifnot(!identical(normalizePath(path), normalizePath(file)))
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")
original_bytes <- readBin(path, "raw", n = file.info(path)$size)
original <- rawToChar(original_bytes)

run_mutation <- function(id, from, to, expected_case) {
  matches <- gregexpr(from, original, fixed = TRUE)[[1L]]
  stopifnot(length(matches) == 1L, matches[[1L]] > 0L)
  log <- file.path("verification/F14", paste0(id, ".log"))
  tryCatch({
    writeBin(charToRaw(sub(from, to, original, fixed = TRUE)), path)
    status <- system2(file.path(R.home("bin"), "Rscript.exe"),
                      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^Archive_Completeness$")),
                      stdout = log, stderr = log)
    failures <- grep("^-- .*Failure", readLines(log, warn = FALSE), value = TRUE)
    stopifnot(status == 1L, any(grepl(expected_case, failures, fixed = TRUE)))
    cat(id, "detected by", expected_case, "\n")
  }, finally = writeBin(original_bytes, path))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size), original_bytes))
}

run_mutation("M-F14-001", "unique(instants[is.finite(instants) & instants %% 3600 == 0])",
             "instants[is.finite(instants) & instants %% 3600 == 0]", "TC-F14-001")
run_mutation("M-F14-002", "covered_hours >= first_hour & covered_hours < end_time",
             "covered_hours >= first_hour", "TC-F14-002")
run_mutation("M-F14-003", "is.finite(instants) & instants %% 3600 == 0",
             "is.finite(instants)", "TC-F14-002")
run_mutation("M-F14-004", "!is.na(values) & !is.na(timestamps)",
             "!is.na(timestamps)", "TC-F14-003")
