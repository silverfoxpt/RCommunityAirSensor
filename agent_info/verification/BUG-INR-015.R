# Run with Rscript --vanilla BUG-INR-015.R <source-directory> <output.pdf>.
# Use "installed" for the source directory to replay an installed package.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
if (args[[1L]] == "installed") {
  library(CoAirSensor)
} else {
  pkgload::load_all(args[[1L]], quiet = TRUE)
}
Sys.unsetenv("REPORT_TEMPLATE_FOLDER")

device <- "DWIHP2270"
status <- tibble::tibble(
  DeviceID = c(device, "DPBUF7716", "DPBRS7478", "A6GWT63H, DeviceID not fetchable", "DVLVC4264"),
  ShortCode = c("YCG", "JWP", "RLP", NA, "PHP"),
  lastReadingReceivedAt = c(rep("2026-12-16T13:00:00Z", 4), NA),
  `Device Online` = c(rep("Yes", 4), NA),
  overallStatus = c(rep("healthy", 4), NA), signalLevel = c(rep("4", 4), NA),
  batteryChargePercent = c(rep(75, 4), NA),
  Power = c(rep("OK", 4), NA), Communication = Power, `Internal Sensors` = Power,
  `Accessory Modules` = Power, Activity = Power
)
archived <- tibble::tibble(
  datasourceId = device, startOfPeriod = "2026-11-01T13:00:00Z",
  pm2_5ConcMass1HourMean.raw = 10, pm2_5ConcMass1HourMean.value = 9,
  no2Conc1HourMean.raw = 4, no2Conc1HourMean.value = 3,
  temperatureInternal1HourMean.raw = 22, temperatureInternal1HourMean.value = 22,
  relHumidInternal1HourMean.raw = 50, relHumidInternal1HourMean.value = 50
)
report_data <- list(
  StatusCheck = status,
  GraphCheck = tibble::tibble(
    sensor_index = device, ShortCode = "YCG", `PM2.5 Graph` = "No problem",
    `NO2 Graph` = "No problem", `Temperature Graph` = "No problem", `Humidity Graph` = "No problem"
  ),
  ArchiveCheck = tibble::tibble(
    DeviceID = device, ShortCode = "YCG", `Daily Label` = "Exist", `Hourly Label` = "Exist",
    `Daily Headers` = "Normal", `Hourly Headers` = "Normal"
  ),
  CompleteCheck = tibble::tibble(
    sensor_index = device, ShortCode = "YCG", Time = "Full", `PM25 Raw` = "Full",
    `PM25 Value` = "Full", `NO2 Raw` = "Full", `NO2 Value` = "Full", `Temp Raw` = "Full",
    `Temp Value` = "Full", `Humid. Raw` = "Full", `Humid. Value` = "Full"
  ),
  RecentSensorData = list(), Archived = list(Hourly = stats::setNames(list(archived), device))
)

template <- CoAirSensor:::default_report_template("Report_ClarityTemplate.Rmd")
template_hash <- tools::md5sum(template)
pdf <- CoAirSensor:::render_report_template(
  template, list(title = "Clarity status layout replay", myData = report_data),
  output_file = args[[2L]], envir = new.env(parent = asNamespace("CoAirSensor"))
)
stopifnot(identical(tools::md5sum(template), template_hash))

pages <- pdftools::pdf_data(pdf)
page <- Filter(function(words) any(words$text == "Communication"), pages)[[1L]]
communication <- subset(page, text == "Communication")
internal <- subset(page, text == "Internal" & abs(y - communication$y) <= 15)
stopifnot(nrow(communication) == 1L, nrow(internal) == 1L)
gap <- internal$x - (communication$x + communication$width)
cat("PDF alarm header gap (points):", gap, "\n")

check_device_label <- function(page, header, table_name) {
  code <- subset(page, text == "Code" & abs(y - header$y) <= 15)
  device <- head(subset(page, text == "A6GWT63H," & y > header$y), 1L)
  next_device <- head(subset(page, text == "DVLVC4264" & y > device$y), 1L)
  stopifnot(nrow(code) == 1L, nrow(device) == 1L, nrow(next_device) == 1L)
  device_rows <- subset(page, x < code$x & y >= device$y & y < next_device$y)
  cat(table_name, "separation from Device ID to Code (points):", code$x - device$x, "\n")
  print(device_rows[, c("text", "x", "y", "width")], row.names = FALSE)
  device_lines <- vapply(split(device_rows$text, device_rows$y), paste, character(1L), collapse = " ")
  identical(unname(device_lines), c("A6GWT63H,", "DeviceID", "not fetchable")) &&
    max(device_rows$x + device_rows$width) < code$x
}

alarm_label_fits <- check_device_label(page, communication, "Alarm history")
current_page <- Filter(function(words) any(words$text == "Battery"), pages)[[1L]]
battery <- subset(current_page, text == "Battery")
stopifnot(nrow(battery) == 1L)
current_label_fits <- check_device_label(current_page, battery, "Current status")
stopifnot(gap > 0, alarm_label_fits, current_label_fits)
