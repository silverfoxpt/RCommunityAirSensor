# Run with Rscript --vanilla and pass the isolated copy of the reporting sources.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1]]))

report_environment <- new.env(parent = baseenv())
report_environment$`%>%` <- magrittr::`%>%`
report_environment$head <- utils::head
sys.source(file.path(arguments[[1]], "Report_HelperClarity.R"), report_environment)
sys.source(file.path(arguments[[1]], "Report_GenerateClarity.R"), report_environment)

# Evaluate the report's actual summary function without running report I/O.
report_statements <- as.list(body(report_environment$generate_clarity_instant_report))
summary_assignment <- Filter(function(statement) {
  is.call(statement) && identical(statement[[1]], as.name("<-")) &&
    identical(statement[[2]], as.name("summarize_issues"))
}, report_statements)
stopifnot(length(summary_assignment) == 1L)
eval(summary_assignment[[1]], report_environment)

measurements <- data.frame(
  startOfPeriod = sprintf("2026-01-01T%02d:00:00Z", 0:4),
  relHumidInternal1HourMean.raw = c(100, 100.5, 101, 101.1, 102)
)
measurements$humidity <- measurements$relHumidInternal1HourMean.raw

show_spikes <- function(column, ...) {
  result <- report_environment$test_sensor_malfunction_result_report_clarity(
    measurements, "startOfPeriod", column,
    "2026-01-01T00:00:00Z", "2026-01-01T05:00:00Z", ...
  )
  cat(column, "|", paste(result$spikes$value, collapse = ", "),
      "|", report_environment$summarize_issues(result, 5), "\n")
}

cat("Runtime:", R.version.string, "\n")
cat("Input (% RH):", paste(measurements$humidity, collapse = ", "), "\n")
cat("Default (documented humidity cutoff 101%):\n")
show_spikes("relHumidInternal1HourMean.raw")
show_spikes("humidity")
cat("Explicit humidity_threshold = 102:\n")
show_spikes("relHumidInternal1HourMean.raw", humidity_threshold = 102)
show_spikes("humidity", humidity_threshold = 102)
