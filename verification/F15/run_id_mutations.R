# Run with Rscript --vanilla and pass an isolated package source copy.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[[1L]]))
source_copy <- normalizePath(args[[1L]], winslash = "/")
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")

run_mutation <- function(id, file, from, to, expected_case) {
  path <- file.path(source_copy, file)
  stopifnot(!identical(normalizePath(path), normalizePath(file)))
  original <- readBin(path, "raw", n = file.info(path)$size)
  source <- rawToChar(original)
  matches <- gregexpr(from, source, fixed = TRUE)[[1L]]
  stopifnot(length(matches) == 1L, matches[[1L]] > 0L)
  log <- file.path("verification/F15", paste0(id, ".log"))
  tryCatch({
    writeBin(charToRaw(sub(from, to, source, fixed = TRUE)), path)
    status <- system2(file.path(R.home("bin"), "Rscript.exe"),
                      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^PurpleAir_IDRange$")),
                      stdout = log, stderr = log)
    failures <- grep("^-- .*Failure", readLines(log, warn = FALSE), value = TRUE)
    stopifnot(status == 1L, any(grepl(expected_case, failures, fixed = TRUE)))
    cat(id, "detected by", expected_case, "\n")
  }, finally = writeBin(original, path))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size), original))
}

run_mutation("M-F15-001", "R/Helper_File.R", "[0-9]{4,6}", "[0-9]{5,}", "TC-F15-001")
run_mutation("M-F15-002", "R/Helper_File.R", "normalize_purpleair_sensor_ids(ids)",
             "ifelse(nchar(ids) == 6, ids, NA_character_)", "TC-F15-002")
run_mutation("M-F15-003", "R/Report_GeneratePurpleAir.R", "sensor_index %in% .env$daily_archive_ids",
             "purrr::map_lgl(sensor_index, function(id) any(startsWith(daily_archive_ids, id)))", "TC-F15-003")
