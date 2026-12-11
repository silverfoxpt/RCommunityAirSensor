# Run with Rscript --vanilla and pass a temporary copy of both report helpers.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1L]]))
source_copy <- arguments[[1L]]
helpers <- new.env(parent = globalenv())
helpers$`%>%` <- magrittr::`%>%`
sys.source(file.path(source_copy, "Report_HelperClarity.R"), helpers)
sys.source(file.path(source_copy, "Report_HelperPurpleAir.R"), helpers)

check_series <- function(platform, column, values) {
  times <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC") + (seq_along(values) - 1L) * 3600
  iso <- function(time) format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  last <- times[length(times)]
  measurements <- data.frame(timestamp = iso(times))
  measurements[[column]] <- values
  if (platform == "Clarity") {
    helpers$test_sensor_malfunction_result_report_clarity(
      measurements, "timestamp", column, iso(times[1L]), iso(last + 3600)
    )
  } else {
    helpers$test_sensor_malfunction_result_report_purpleAir(
      measurements, "timestamp", column, as.numeric(times[1L]), as.numeric(last)
    )
  }
}

cat("Runtime:", R.version.string, "\n")
for (platform in c("Clarity", "PurpleAir")) {
  cat("\n", platform, "\n", sep = "")
  pm25 <- if (platform == "Clarity") "pm2_5ConcMass1HourMean.value" else "pm2.5_atm"
  humidity <- if (platform == "Clarity") "relHumidInternal1HourMean.raw" else "humidity"

  for (values in list(1:20, 1:21, c(1:19, NA_real_))) {
    rising <- sum(diff(values) > 0, na.rm = TRUE)
    result <- check_series(platform, pm25, values)
    cat("Rising comparisons / readings:", rising, "/", length(values), "| trend flagged:",
        result$trends_flag, "\n")
  }
  for (hours in c(12L, 13L)) {
    values <- rep(50, hours + 1L)
    pm_result <- check_series(platform, pm25, values)
    humidity_result <- check_series(platform, humidity, values)
    cat("Constant run:", hours, "elapsed hours | PM2.5 flags:", nrow(pm_result$prolonged_sequences),
        "| humidity flags:", nrow(humidity_result$prolonged_sequences), "\n")
  }
  result <- check_series(platform, pm25, c(99, 100, 100.1))
  cat("PM2.5 sample: 99, 100, 100.1 | spike values:", result$spikes$value, "\n")
}
