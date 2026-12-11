# Run with Rscript --vanilla and pass a temporary copy of the relevant source tree.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1L]]))
source_copy <- arguments[[1L]]
report <- new.env(parent = globalenv())
report$`%>%` <- magrittr::`%>%`
report$months <- function(n) lubridate::period(month = n)
report$days <- function(n) lubridate::period(day = n)
sys.source(file.path(source_copy, "R", "Analysis_HelperFunction.R"), envir = report)

show_annotations <- function(name, plot) {
  cat("\n", name, " plot annotations:\n", sep = "")
  layers <- ggplot2::ggplot_build(plot)$data
  for (layer in layers) {
    if ("label" %in% names(layer)) {
      cat("y =", paste(unique(layer$y), collapse = ", "),
          "|", paste(deparse(layer$label), collapse = ""), "\n")
    }
  }
  if (!is.null(plot$labels$caption)) cat("Caption:", plot$labels$caption, "\n")
}

cat("Runtime:", R.version.string, "\n")
hourly_values <- c(40, rep(10, 23))
cat("Illustrative hour at 40 and 23 hours at 10 average to", mean(hourly_values), "over 24 hours.\n")
daily <- data.frame(startOfPeriod = "2026-04-02T05:00:00Z", raw = mean(hourly_values),
                    calibrated = mean(hourly_values))
hourly <- data.frame(
  startOfPeriod = format(as.POSIXct("2026-04-02 05:00:00", tz = "UTC") +
                           (0:23 * 3600), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  calibrated = hourly_values
)
show_annotations("Daily PM2.5", report$generate_scatter_plot_data(
  daily, "raw", "calibrated", "PM2.5", "Daily example", start_date = as.Date("2026-04-01")
))
show_annotations("Hourly PM2.5 by hour of day", report$generate_diurnal_boxplot_data(
  hourly, "calibrated", "PM2.5", "Hourly example"
))

monitor_info <- data.frame(DeviceID = c("SENSOR-A", "SENSOR-B"),
                           ShortCode = c("AAA", "BBB"), Type = c("Sensor", "Sensor"))
no2 <- list(
  "SENSOR-A" = data.frame(no2Conc1HourMean.raw = c(5, 15, 25), no2Conc1HourMean.value = c(6, 16, 26)),
  "SENSOR-B" = data.frame(no2Conc1HourMean.raw = c(7, 17, 27), no2Conc1HourMean.value = c(8, 18, 28))
)
report$params <- list(debugTurnOn = TRUE, myData = list(
  CombinedHourNoPPARef = no2, CombinedHourNoPPA = no2,
  CombinedInfoNoPPARef = monitor_info, CombinedInfoNoPPA = monitor_info
))
template <- file.path(source_copy, "data-raw", "Analysis_TemplateNO2.Rmd")
code <- knitr::purl(text = readLines(template, warn = FALSE), documentation = 0, quiet = TRUE, envir = report)
stats_calls <- Filter(function(expr) {
  is.call(expr) && identical(expr[[1L]], as.name("generate_descriptive_stats_table"))
}, parse(text = code))
stopifnot(length(stats_calls) == 2L)
cat("\nNO2 descriptive table calls:\n")
for (call in stats_calls) {
  table <- eval(call, report)
  cat("Metric:", call[[3L]], "| supplied label:", call[[4L]],
      "| counts:", paste(table$body$dataset$Count, collapse = ", "), "\n")
  cat("Displayed column headers:", paste(unlist(table$header$dataset), collapse = " | "), "\n")
}
