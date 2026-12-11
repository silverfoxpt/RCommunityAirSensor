# Run with Rscript --vanilla and pass a temporary copy of R/Analysis_HelperFunction.R.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, file.exists(arguments[[1L]]))

report <- new.env(parent = globalenv())
report$`%>%` <- magrittr::`%>%`
sys.source(arguments[[1L]], envir = report)

monitor_info <- data.frame(
  DeviceID = c("SENSOR-A", "SENSOR-B"), ShortCode = c("AAA", "BBB"),
  Type = c("Sensor", "Sensor")
)
readings <- c(10, 20, 500, 600)
datafiles <- list(
  `SENSOR-A` = data.frame(pm2_5ConcMass24HourMean.raw = readings),
  `SENSOR-B` = data.frame(pm2_5ConcMass24HourMean.raw = c(12, 24, 36))
)

report_table <- report$generate_descriptive_stats_table(
  datafiles, "pm2_5ConcMass24HourMean.raw", "PM 2.5 Raw, Daily", monitor_info
)
cat(R.version.string, "\n")
cat("SENSOR-A input readings:", paste(readings, collapse = ", "), "\n")
cat("SENSOR-A table output:\n")
result <- report_table$body$dataset
print(result[result$Datasource == "SENSOR-A", c("Count", "Median", "Maximum")], row.names = FALSE)
cat("Summary of all four supplied readings:\n")
print(data.frame(Count = length(readings), Median = stats::median(readings), Maximum = max(readings)),
      row.names = FALSE)
