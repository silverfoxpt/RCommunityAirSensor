# Run against the temporary package source copy from the repository root.
# Pass --timezone for report clock changes or --plot-range for the earlier display limit.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) %in% 1:2, dir.exists(arguments[[1L]]))
source_copy <- normalizePath(arguments[[1L]], winslash = "/")
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")
timezone_cases <- identical(arguments[2L], "--timezone")
test_filter <- if (timezone_cases) "^Report_Timezone$" else "^Analysis_TableCutoff$"

run_mutation <- function(id, from, to, expected_case, file = "R/Analysis_HelperFunction.R") {
  path <- file.path(source_copy, file)
  stopifnot(!identical(normalizePath(path), normalizePath(file)))
  original_bytes <- readBin(path, "raw", n = file.info(path)$size)
  original <- rawToChar(original_bytes)
  matches <- gregexpr(from, original, fixed = TRUE)[[1L]]
  stopifnot(length(matches) == 1L, matches[[1L]] > 0L)
  log <- file.path("verification/F13", paste0(id, ".log"))
  tryCatch({
    writeBin(charToRaw(sub(from, to, original, fixed = TRUE)), path)
    status <- system2(file.path(R.home("bin"), "Rscript.exe"),
                      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote(test_filter)),
                      stdout = log, stderr = log)
    failures <- grep("^-- .*(Failure|Error)", readLines(log, warn = FALSE), value = TRUE)
    stopifnot(status == 1L, any(grepl(expected_case, failures, fixed = TRUE)))
    cat(id, "detected by", expected_case, "\n")
  }, finally = writeBin(original_bytes, path))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size), original_bytes))
}

if (timezone_cases) {
  run_mutation("M-F13-008", "hourTime = factor(lubridate::hour(startOfPeriod)",
               "hourTime = factor(lubridate::hour(lubridate::with_tz(startOfPeriod, 'UTC'))", "TC-F13-010")
  run_mutation("M-F13-009", "params$timezone <- timezone", "invisible(NULL)", "TC-F13-013", "R/Helper_Time.R")
  run_mutation("M-F13-010", "previous_month_bounds(report_date, tz = timezone, iso8601 = FALSE, nextMonth = TRUE)",
               "previous_month_bounds(report_date, tz = 'UTC', iso8601 = FALSE, nextMonth = TRUE)",
               "TC-F13-016", "R/Report_GeneratePurpleAir.R")
} else if (identical(arguments[2L], "--plot-range")) {
  run_mutation("M-F13-004", "ggplot2::coord_cartesian(ylim = c(0, analysis_plot_max))",
               "ggplot2::ylim(0, analysis_plot_max)", "TC-F13-007")
  run_mutation("M-F13-005", "which(values > analysis_plot_max)",
               "which(values >= analysis_plot_max)", "TC-F13-007")
  run_mutation("M-F13-006", "format_entries(entries[!above_table_cutoff],",
               "format_entries(character(),", "TC-F13-004")
  run_mutation("M-F13-007", "readings$value > analysis_table_cutoff",
               "readings$value >= analysis_table_cutoff", "TC-F13-003")
} else {
  run_mutation("M-F13-001", "which(values > analysis_table_cutoff)",
               "which(values >= analysis_table_cutoff)", "TC-F13-003")
  run_mutation("M-F13-002", "data$startOfPeriod[above]", "NULL", "TC-F13-002")
  run_mutation("M-F13-003", "if (show_cutoff_details) cat(attr(myGraph, \"analysis_cutoff_details\"))",
               "invisible(NULL)", "TC-F13-004")
}
