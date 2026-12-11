# Run with Rscript --vanilla and pass a temporary directory containing the R helpers.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[[1L]]))
report <- new.env(parent = globalenv())
report$`%>%` <- magrittr::`%>%`
for (file in c("Helper_Time.R", "Report_HelperClarity.R", "Report_HelperPurpleAir.R")) {
  sys.source(file.path(args[[1L]], file), envir = report)
}
shared_helper <- file.path(args[[1L]], "Report_HelperCompleteness.R")
if (file.exists(shared_helper)) sys.source(shared_helper, envir = report)

hours <- paste0("2026-04-30T", c("20", "21", "22", "23"), ":00:00Z")
scenarios <- list(
  "One duplicate replacing a missing hour" = hours[c(1, 2, 2, 4)],
  "One row from May replacing a missing hour" = c(hours[c(1, 2, 4)], "2026-05-01T00:00:00Z"),
  "Two duplicate rows and one missing hour" = hours[c(1, 2, 2, 2, 4)]
)
cat(R.version.string, "\n")
cat("Expected April hours:", paste(hours, collapse = ", "), "\n")
archive_result <- function(helper, field, data) {
  if ("start_time" %in% names(formals(helper))) {
    helper("TEST", field, data, length(hours), start_time = hours[1L])
  } else {
    helper("TEST", field, data, length(hours))
  }
}
for (case in names(scenarios)) {
  readings <- scenarios[[case]]
  clarity <- list(TEST = data.frame(startOfPeriod = readings, pm2_5 = 15))
  purpleair <- list(TEST = data.frame(time_stamp = readings, pm2.5 = 15))
  cat("\n", case, "\n", sep = "")
  cat("Archive rows:", paste(readings, collapse = ", "), "\n")
  cat("Clarity time / PM2.5:", archive_result(report$check_missing_data_report_clarity, "startOfPeriod", clarity),
      "/", archive_result(report$check_missing_data_report_clarity, "pm2_5", clarity), "\n")
  cat("PurpleAir time / PM2.5:", archive_result(report$check_missing_data_report_purpleAir, "time_stamp", purpleair),
      "/", archive_result(report$check_missing_data_report_purpleAir, "pm2.5", purpleair), "\n")
  cat("Distinct expected hours present:", length(intersect(readings, hours)), "of", length(hours), "\n")
}

last_hour_check <- report$test_sensor_malfunction_result_report_clarity(
  data.frame(startOfPeriod = hours[3L], pm2_5 = 15), "startOfPeriod", "pm2_5",
  hours[3L], "2026-05-01T00:00:00Z"
)
cat("\nClarity recent-data check with 23:00 missing and midnight as the exclusive end:\n")
print(last_hour_check$missing_timestamps$timestamp)
